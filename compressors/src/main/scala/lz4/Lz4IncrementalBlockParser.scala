/*
 * ReMoZ | lz4 | Lz4IncrementalBlockParser
 * A verified LZ4 sequence: its literal payload is retained in a separate ordered queue.
 */

package modularhwcomp.formats.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.families.lz.{KnownExtentLzParser,LzLiteralRunPacker}
import modularhwcomp.infrastructure.SynchronousScalarFifo
import modularhwcomp.protocol._

/** A verified LZ4 sequence: its literal payload is retained in a separate ordered queue. */
private[lz4] class ValidatedLz4Sequence(width: Int) extends Bundle {
  val literals = UInt(width.W)
  val distance = UInt(16.W)
  val matched = UInt(width.W)
  val lastOutput = Bool()
}

/** Parse a block of known byte and decoded extent in input order. The literal
  * packer and scalar FIFO are library modules. Release a sequence descriptor
  * only after checking its offset, length extensions and projected extent.
  * Later sequence headers may arrive while the preceding tokens are replayed.
  * A late error invalidates the frame, including any previously emitted prefix.
  * The commanding parent resets both queues between frames.
  */
class Lz4IncrementalBlockParser(val maxBlockBytes: Int = 4144,
    val maxDecodedBytes: Int = 4096, val tokenLiteralBytes: Int = 8)
    extends KnownExtentLzParser(maxBlockBytes,maxDecodedBytes,tokenLiteralBytes) {
  require(maxBlockBytes >= 1 && maxDecodedBytes >= 1 && tokenLiteralBytes >= 1 && tokenLiteralBytes <= maxDecodedBytes)
  private val bw = math.max(1,log2Ceil(maxBlockBytes+1))
  private val dw = math.max(5,log2Ceil(maxDecodedBytes+1))
  private val idle :: token :: literalExtension :: literals :: offsetLo :: offsetHi :: matchExtension :: publish :: finished :: failed :: Nil = Enum(10)
  private val state = RegInit(idle)
  private val extent = Reg(UInt(bw.W));private val decoded = Reg(UInt(dw.W))
  private val accepted = RegInit(0.U(bw.W));private val produced = RegInit(0.U(dw.W))
  private val run = Reg(UInt(dw.W));private val remaining = Reg(UInt(dw.W))
  private val length = Reg(UInt(dw.W));private val extendedMatch = Reg(Bool())
  private val distance = Reg(UInt(16.W));private val low = Reg(UInt(8.W))
  private val terminalLiterals = Reg(Bool());private val endOfInput = Reg(Bool())
  private val descriptor = Reg(new ValidatedLz4Sequence(dw));private val failure = Reg(StreamStatus())
  private val packer = Module(new LzLiteralRunPacker(tokenLiteralBytes))
  private val storage = Module(new SynchronousScalarFifo(math.max(2,(maxDecodedBytes+tokenLiteralBytes-1)/tokenLiteralBytes),
    tokenLiteralBytes*8, responseDepth=3,useExplicitBlockRam=true))
  private val sequences = Module(new Queue(new ValidatedLz4Sequence(dw),2))
  storage.io.enq.valid := packer.io.out.valid
  storage.io.enq.bits := packer.io.out.bits.literalData
  packer.io.out.ready := storage.io.enq.ready
  assert(!packer.io.error.valid,"invalid internal literal-run framing")
  sequences.io.enq.valid := state===publish
  sequences.io.enq.bits := descriptor
  io.acceptedBytes := accepted;io.done := state===finished
  io.error.valid := state===failed;io.error.bits := failure
  private val seenNext = accepted +& 1.U
  private val last = seenNext===extent
  private val markerOK = io.in.bits.nBytes===1.U && io.in.bits.frameStart===(accepted===0.U) &&
    io.in.bits.frameEnd===last
  private val byte = io.in.bits.data
  private val reading = state===token || state===literalExtension || state===literals ||
    state===offsetLo || state===offsetHi || state===matchExtension
  io.in.ready := reading && (state=/=literals || packer.io.in.ready)
  packer.io.in.valid := state===literals && io.in.valid && markerOK
  packer.io.in.bits.data := byte;packer.io.in.bits.nBytes := 1.U
  packer.io.in.bits.frameStart := remaining===run;packer.io.in.bits.frameEnd := remaining===1.U

  private def reject(code: StreamStatus.Type): Unit = {failure:=code;state:=failed}
  private def submit(lit: UInt, off: UInt, mat: UInt, terminal: Bool): Unit = {
    val next = produced +& lit +& mat
    when(next>decoded) {reject(StreamStatus.CapacityExceeded)}
      .elsewhen(terminal && next=/=decoded) {reject(StreamStatus.LengthMismatch)}
      .elsewhen(!lit.orR && !mat.orR) {
        when(terminal && next===decoded){state:=finished}.otherwise{reject(StreamStatus.MalformedStream)}
      }.otherwise {
        descriptor.literals:=lit;descriptor.distance:=off;descriptor.matched:=mat
        descriptor.lastOutput:=next===decoded;produced:=next;endOfInput:=terminal;state:=publish
      }
  }
  private def openRun(n: UInt): Unit = {
    val end = seenNext +& n
    when(n>maxDecodedBytes.U || produced+&n>decoded || end>extent){reject(StreamStatus.CapacityExceeded)}
      .elsewhen(end=/=extent && end+&1.U===extent){reject(StreamStatus.MalformedStream)}
      .otherwise {
        run:=n;remaining:=n;terminalLiterals:=end===extent
        when(n.orR){state:=literals}
          .elsewhen(end===extent){submit(0.U,0.U,0.U,true.B)}
          .otherwise{state:=offsetLo}
      }
  }
  when(io.start) {
    assert(state===idle);extent:=io.encodedBytes;decoded:=io.decodedBytes;accepted:=0.U;produced:=0.U;state:=token
  }
  when(io.in.fire) {
    accepted:=seenNext
    when(!markerOK) {reject(StreamStatus.ProtocolViolation)}
    .otherwise {
      switch(state) {
        is(token){
          extendedMatch:=byte(3,0)===15.U;length:=byte(3,0)+&4.U
          when(byte(7,4)===15.U){
            run:=15.U;when(last){reject(StreamStatus.MalformedStream)}.otherwise{state:=literalExtension}
          }.otherwise{openRun(byte(7,4))}
        }
        is(literalExtension){
          val n=run+&byte
          when(n>maxDecodedBytes.U){reject(StreamStatus.CapacityExceeded)}
            .elsewhen(byte===255.U){run:=n;when(last){reject(StreamStatus.MalformedStream)}}
            .otherwise{openRun(n)}
        }
        is(literals){
          remaining:=remaining-1.U
          when(remaining===1.U){when(terminalLiterals){submit(run,0.U,0.U,true.B)}.otherwise{state:=offsetLo}}
        }
        is(offsetLo){low:=byte;when(last){reject(StreamStatus.MalformedStream)}.otherwise{state:=offsetHi}}
        is(offsetHi){
          val off=Cat(byte,low);distance:=off
          when(off===0.U || off>produced+&run){reject(StreamStatus.InvalidOffset)}
            .elsewhen(extendedMatch){
              when(last){reject(StreamStatus.MalformedStream)}.otherwise{state:=matchExtension}
            }.otherwise{submit(run,off,length,last)}
        }
        is(matchExtension){
          val n=length+&byte
          when(n>maxDecodedBytes.U){reject(StreamStatus.CapacityExceeded)}
            .elsewhen(byte===255.U){length:=n;when(last){reject(StreamStatus.MalformedStream)}}
            .otherwise{submit(run,distance,n,last)}
        }
      }
    }
  }
  when(sequences.io.enq.fire){state:=Mux(endOfInput,finished,token)}

  private val cursor=RegInit(0.U(dw.W));private val firstToken=RegInit(true.B)
  private val seq=sequences.io.deq.bits
  private val literal=cursor<seq.literals
  private val left=seq.literals-cursor
  private val lanes=Mux(left>tokenLiteralBytes.U,tokenLiteralBytes.U,left)
  private val lastToken=(!literal || (left<=tokenLiteralBytes.U && seq.matched===0.U))
  io.out.valid:=sequences.io.deq.valid && (!literal || storage.io.deq.valid)
  io.out.bits.kind:=Mux(literal,LzTokenKind.Literal,LzTokenKind.Match)
  io.out.bits.literalData:=Mux(literal,storage.io.deq.bits,0.U)
  io.out.bits.literalLength:=Mux(literal,lanes,0.U)
  io.out.bits.offset:=Mux(literal,0.U,seq.distance)
  io.out.bits.matchLength:=Mux(literal,0.U,seq.matched)
  io.out.bits.frameStart:=firstToken;io.out.bits.frameEnd:=lastToken && seq.lastOutput
  storage.io.deq.ready:=sequences.io.deq.valid && literal && io.out.ready
  sequences.io.deq.ready:=io.out.fire && lastToken
  when(io.out.fire){firstToken:=false.B;cursor:=Mux(lastToken,0.U,cursor+lanes)}
}
