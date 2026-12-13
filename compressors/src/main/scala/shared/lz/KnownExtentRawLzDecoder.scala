/*
 * ReMoZ | shared / lz | KnownExtentRawLzDecoder
 *
 * - Input: cfg (FrameCommand).
 * - Outputs: out (ByteBeat), parserDone (Bool).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/** One known-extent command and result per block. Reuse the same token history,
  * output skid queue, accepted-transfer counters and error recovery for each
  * grammar. Only the parser is supplied by the codec. Output is provisional
  * until the successful result; a failed command must be discarded by its client.
  */
abstract class KnownExtentRawLzDecoder(blockCap:Int,plainCap:Int,lanes:Int,
    window:Int,sourceIdValue:Int,cutTokens:Boolean,parserGen: => KnownExtentLzParser) extends Module {
  require(window>=plainCap && isPow2(window) && sourceIdValue>=0 && sourceIdValue<65536)
  val io=IO(new Bundle {
    val cfg=Flipped(Decoupled(new FrameCommand));val in=Flipped(Decoupled(new ByteBeat(1)))
    val out=Decoupled(new ByteBeat(1));val result=Decoupled(new FrameResult(1))
    val parserDone=Output(Bool());val parserError=Valid(StreamStatus())
  })
  private val idle :: active :: drain :: result :: clear :: Nil=Enum(5)
  private val state=RegInit(idle);private val terminal=Reg(new FrameResult(1))
  private val id=Reg(UInt(16.W));private val delivered=RegInit(0.U(64.W))
  private val failure=Reg(StreamStatus());private val received=Reg(UInt(64.W))
  private val childReset=reset.asBool || state===clear || state===drain
  private val parser=withReset(childReset){Module(parserGen)}
  private val history=withReset(childReset){Module(new LzHistoryReplay(lanes,window,sourceIdValue,
    useBlockRamHistory=true,overlapTokenHandoff=true))}
  // Decouple irreversible external handshakes from clearing speculative work.
  // Even on failure, a previously offered stalled byte remains valid and stable.
  private val output=Module(new Queue(new ByteBeat(1),2,pipe=true))
  io.out<>output.io.deq
  private val supported=io.cfg.bits.contractVersion===ProtocolVersion.current.U && io.cfg.bits.elementBits===8.U &&
    !io.cfg.bits.signedData && io.cfg.bits.inputCountKnown && io.cfg.bits.sourceCountKnown &&
    io.cfg.bits.inputItemCount>=1.U && io.cfg.bits.inputItemCount<=blockCap.U &&
    io.cfg.bits.sourceItemCount<=plainCap.U && io.cfg.bits.flags===0.U
  io.cfg.ready:=state===idle && history.io.cfg.ready
  history.io.cfg.valid:=io.cfg.fire && supported;history.io.cfg.bits:=io.cfg.bits
  history.io.cfg.bits.inputCountKnown:=false.B;history.io.cfg.bits.inputItemCount:=0.U
  parser.io.start:=io.cfg.fire && supported
  parser.io.encodedBytes:=io.cfg.bits.inputItemCount;parser.io.decodedBytes:=io.cfg.bits.sourceItemCount
  private val histBad=history.io.result.valid && history.io.result.bits.status=/=StreamStatus.Success
  private val bad=parser.io.error.valid || histBad
  parser.io.in.bits:=io.in.bits;parser.io.in.valid:=state===active && !bad && io.in.valid
  io.in.ready:=state===active && !bad && parser.io.in.ready
  if(cutTokens){
    // A real single-entry register (no combinational fall-through), replaceable
    // on retirement. It isolates descriptor selection from history validation;
    // on failure a private unconsumed token is discarded with both children.
    val cut=withReset(childReset){Module(new ElasticBuffer(new LzToken(lanes),entries=1))}
    cut.io.in<>parser.io.out
    history.io.in.bits:=cut.io.out.bits;history.io.in.valid:=state===active && !bad && cut.io.out.valid
    cut.io.out.ready:=state===active && !bad && history.io.in.ready
  }else{
    history.io.in.bits:=parser.io.out.bits;history.io.in.valid:=state===active && !bad && parser.io.out.valid
    parser.io.out.ready:=state===active && !bad && history.io.in.ready
  }
  output.io.enq.bits:=history.io.out.bits;output.io.enq.valid:=state===active && !bad && history.io.out.valid
  history.io.out.ready:=state===active && !bad && output.io.enq.ready
  history.io.result.ready:=false.B
  io.parserError.valid:=state===active && parser.io.error.valid;io.parserError.bits:=parser.io.error.bits
  io.parserDone:=state===active && parser.io.done
  io.result.valid:=state===result;io.result.bits:=terminal
  when(io.out.fire){delivered:=delivered+1.U}
  private def finish(code:StreamStatus.Type,bytesIn:UInt,bytesOut:UInt,tag:UInt):Unit={
    terminal.frameId:=tag;terminal.sourceId:=sourceIdValue.U;terminal.status:=code;terminal.inputItems:=bytesIn
    terminal.outputItems(0):=bytesOut;terminal.outputBytes(0):=bytesOut;terminal.blockCount:=0.U;state:=result
  }
  when(io.cfg.fire){
    assert(!output.io.deq.valid);id:=io.cfg.bits.frameId;delivered:=0.U
    when(supported){state:=active}.otherwise{finish(StreamStatus.UnsupportedConfig,0.U,0.U,io.cfg.bits.frameId)}
  }
  when(state===active){
    when(bad){
      received:=parser.io.acceptedBytes;failure:=Mux(parser.io.error.valid,parser.io.error.bits,history.io.result.bits.status)
      state:=drain
    }.elsewhen(parser.io.done && history.io.result.valid && !output.io.deq.valid){
      assert(history.io.result.bits.outputBytes(0)===delivered)
      history.io.result.ready:=true.B;finish(StreamStatus.Success,parser.io.acceptedBytes,delivered,id)
    }
  }
  when(state===drain && !output.io.deq.valid){finish(failure,received,delivered,id)}
  when(io.result.fire){state:=clear}
  when(state===clear){state:=idle}
}
