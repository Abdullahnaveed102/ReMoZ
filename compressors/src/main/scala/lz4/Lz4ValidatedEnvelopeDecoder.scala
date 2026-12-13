/*
 * ReMoZ | lz4 | Lz4ValidatedEnvelopeDecoder
 *
 * - Input: cfg (FrameCommand).
 * - Output: out (ByteBeat).
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ByteUnpacker
import modularhwcomp.formats.lz4.{Lz4BlockExtentChecker,Lz4ContainerReader}
import modularhwcomp.infrastructure.CommittedByteFrameReplay
import modularhwcomp.protocol._

/** Complete bounded L4I1 decoder. The existing envelope reader validates the
  * entire file before its body is parsed. The incremental raw decoder replays
  * earlier validated sequences while it parses later ones. By default the
  * shared commit buffer exposes no bytes until the raw decoder succeeds.
  *
  * With atomicOutput=false a malformed *body* can expose provisional bytes
  * which must be discarded on a failed terminal. Unknown input/decoded byte
  * counts are permitted at configuration: the validated header supplies both
  * exact lengths to the raw decoder. Each independent block begins with an
  * empty history (no external dictionary), so a history of maxDecodedBytes
  * represents every legal reference for these bounded frames. With
  * prevalidatePayload=true and atomicOutput=false the parent taps accepted
  * container bytes and checks the complete input grammar before replay. This
  * prevents a malformed input producing a prefix, but is not an execution-
  * commit barrier for a subsequent hardware fault or a corrupted RAM.
  */
class Lz4ValidatedEnvelopeDecoder(val maxDecodedBytes: Int=4096, val inBytes: Int=4,
    val atomicOutput: Boolean=true,val tokenLiteralBytes:Int=8,val moduleId:Int=521,
    val prevalidatePayload:Boolean=false,val registerHistoryTokens:Boolean=false) extends Module {
  def this(maxDecodedBytes:Int,inBytes:Int,atomicOutput:Boolean,tokenLiteralBytes:Int,moduleId:Int)=
    this(maxDecodedBytes,inBytes,atomicOutput,tokenLiteralBytes,moduleId,false,false)
  def this(maxDecodedBytes:Int,inBytes:Int,atomicOutput:Boolean,tokenLiteralBytes:Int,moduleId:Int,prevalidatePayload:Boolean)=
    this(maxDecodedBytes,inBytes,atomicOutput,tokenLiteralBytes,moduleId,prevalidatePayload,false)
  require(!atomicOutput || !prevalidatePayload,"choose either an execution-commit barrier or grammar prevalidation")
  require(maxDecodedBytes>=4 && maxDecodedBytes<=65536 && isPow2(maxDecodedBytes))
  require(inBytes>=1 && inBytes<=64 && tokenLiteralBytes>=1 && tokenLiteralBytes<=maxDecodedBytes)
  require(moduleId>=0 && moduleId<65536)
  private val maxPayload=maxDecodedBytes+maxDecodedBytes/255+32
  private val maxFile=maxPayload+24
  val io=IO(new Bundle {
    val cfg=Flipped(Decoupled(new FrameCommand));val in=Flipped(Decoupled(new ByteBeat(inBytes)))
    val out=Decoupled(new ByteBeat(1));val result=Decoupled(new FrameResult(1))
  })
  private val idle::collect::configure::body::report::clear::Nil=Enum(6)
  private val phase=RegInit(idle);private val resetChildren=reset.asBool || phase===clear
  private val unpack=withReset(resetChildren){Module(new ByteUnpacker(inBytes))}
  private val envelope=withReset(resetChildren){Module(new Lz4ContainerReader(maxPayload,maxDecodedBytes,true,true))}
  private val raw=withReset(resetChildren){Module(new Lz4IncrementalRawBlockDecoder(maxPayload,maxDecodedBytes,tokenLiteralBytes,maxDecodedBytes,moduleId,registerHistoryTokens))}
  private val cmd=Reg(new FrameCommand);private val encoded=Reg(UInt(log2Ceil(maxPayload+1).W))
  private val decoded=Reg(UInt(log2Ceil(maxDecodedBytes+1).W))
  private val accepted=RegInit(0.U(log2Ceil(maxFile+inBytes+1).W));private val closed=RegInit(false.B)
  private val terminal=Reg(new FrameResult(1))
  private def finish(reason:StreamStatus.Type,bytesIn:UInt,bytesOut:UInt,id:UInt):Unit={
    terminal.status:=reason;terminal.frameId:=id;terminal.sourceId:=moduleId.U
    terminal.inputItems:=bytesIn;terminal.outputItems(0):=bytesOut;terminal.outputBytes(0):=bytesOut
    terminal.blockCount:=Mux(reason===StreamStatus.Success,1.U,0.U);phase:=report
  }
  io.result.valid:=phase===report;io.result.bits:=terminal;io.cfg.ready:=phase===idle
  when(io.cfg.fire){
    val b=io.cfg.bits;cmd:=b;accepted:=0.U;closed:=false.B
    val supported=b.contractVersion===ProtocolVersion.current.U && !b.signedData && b.flags===0.U &&
      (b.elementBits===8.U || b.elementBits===16.U || b.elementBits===32.U) &&
      (!b.inputCountKnown || (b.inputItemCount>=25.U && b.inputItemCount<=maxFile.U)) &&
      (!b.sourceCountKnown || b.sourceItemCount<=maxDecodedBytes.U)
    when(supported){phase:=collect}.otherwise{finish(StreamStatus.UnsupportedConfig,0.U,0.U,b.frameId)}
  }
  private val next=accepted+&io.in.bits.nBytes
  private val protocolOK=io.in.bits.nBytes=/=0.U && io.in.bits.nBytes<=inBytes.U && io.in.bits.frameStart===(accepted===0.U)
  private val extentOK= !cmd.inputCountKnown || (next<=cmd.inputItemCount && io.in.bits.frameEnd===(next===cmd.inputItemCount))
  private val accepting=phase===collect && !closed && !envelope.io.error.valid
  private val safe=protocolOK && extentOK && next<=maxFile.U
  io.in.ready:=accepting && (!safe || unpack.io.in.ready)
  unpack.io.in.valid:=accepting && io.in.valid && safe;unpack.io.in.bits:=io.in.bits
  when(io.in.fire){
    accepted:=next
    when(!safe){finish(Mux(!protocolOK,StreamStatus.ProtocolViolation,Mux(next>maxFile.U,StreamStatus.CapacityExceeded,
      StreamStatus.LengthMismatch)),next,0.U,cmd.frameId)}.elsewhen(io.in.bits.frameEnd){closed:=true.B}
  }
  envelope.io.in<>unpack.io.out
  private val grammarError=WireDefault(false.B);private val grammarStatus=WireDefault(StreamStatus.MalformedStream)
  if(prevalidatePayload){
    val g=withReset(resetChildren){Module(new Lz4BlockExtentChecker(maxPayload,maxDecodedBytes))}
    val at=RegInit(0.U(log2Ceil(maxFile+1).W));val take=envelope.io.in.fire;val b=envelope.io.in.bits.data
    // The envelope validates the complete 64-bit fields; a successful header
    // guarantees our low-bit copy represents the exact two extents.
    def smallLength(first:Int,width:Int):UInt={
      val value=RegInit(0.U(width.W))
      for(i<-0 until ((width+7)/8)){when(take && at===(first+i).U){value:=value | (b << (8*i))}}
      when(io.cfg.fire){value:=0.U}
      value
    }
    g.io.decoded:=smallLength(8,log2Ceil(maxDecodedBytes+1));g.io.encoded:=smallLength(16,log2Ceil(maxPayload+1))
    g.io.start:=take && at===23.U;g.io.byte.valid:=take && at>=24.U;g.io.byte.bits:=b
    when(take){at:=at+1.U};when(io.cfg.fire){at:=0.U}
    grammarError:= !g.io.done;grammarStatus:=Mux(g.io.error.valid,g.io.error.bits,StreamStatus.MalformedStream)
  }
  envelope.io.header.ready:=phase===collect && !envelope.io.error.valid
  when(envelope.io.header.fire){
    val h=envelope.io.header.bits
    when(h.elementBits=/=cmd.elementBits || (cmd.sourceCountKnown && cmd.sourceItemCount=/=h.sourceBytes)){
      finish(StreamStatus.LengthMismatch,accepted,0.U,cmd.frameId)
    }.elsewhen(grammarError){finish(grammarStatus,accepted,0.U,cmd.frameId)}
      .otherwise{encoded:=h.payloadBytes;decoded:=h.sourceBytes;phase:=configure}
  }
  when(phase===collect && envelope.io.error.valid){finish(envelope.io.error.bits,accepted,0.U,cmd.frameId)}
  raw.io.cfg.bits:=cmd;raw.io.cfg.bits.elementBits:=8.U;raw.io.cfg.bits.inputCountKnown:=true.B
  raw.io.cfg.bits.inputItemCount:=encoded;raw.io.cfg.bits.sourceCountKnown:=true.B;raw.io.cfg.bits.sourceItemCount:=decoded
  raw.io.in.bits:=envelope.io.out.bits;raw.io.in.valid:=phase===body && envelope.io.out.valid
  envelope.io.out.ready:=phase===body && raw.io.in.ready
  raw.io.cfg.valid:=phase===configure
  when(raw.io.cfg.fire){phase:=body}
  if (atomicOutput){
    val commit=withReset(resetChildren){Module(new CommittedByteFrameReplay(1,maxDecodedBytes))}
    // Empty successful frames have no descriptor or data to replay.
    val nonempty=decoded.orR
    raw.io.cfg.valid:=phase===configure && (!nonempty || commit.io.start.ready)
    commit.io.start.bits:=cmd.frameId;commit.io.start.valid:=phase===configure && nonempty && raw.io.cfg.ready
    commit.io.in.bits:=raw.io.out.bits;commit.io.in.valid:=phase===body && nonempty && raw.io.out.valid
    raw.io.out.ready:=phase===body && nonempty && commit.io.in.ready
    commit.io.terminal.bits:=raw.io.result.bits;commit.io.terminal.valid:=phase===body && nonempty && raw.io.result.valid
    raw.io.result.ready:=phase===body && (!nonempty || commit.io.terminal.ready)
    commit.io.descriptor.ready:=phase===body;io.out<>commit.io.out;commit.io.outcome.ready:=phase===body
    when(commit.io.outcome.fire){val r=commit.io.outcome.bits;finish(r.status,accepted,r.replayedBytes,cmd.frameId)}
    when(raw.io.result.fire && !nonempty){finish(raw.io.result.bits.status,accepted,0.U,cmd.frameId)}
  }else{
    io.out<>raw.io.out;raw.io.result.ready:=phase===body
    when(raw.io.result.fire){val r=raw.io.result.bits;finish(r.status,accepted,r.outputBytes(0),cmd.frameId)}
  }
  when(io.result.fire){phase:=clear};when(phase===clear){phase:=idle}
}
