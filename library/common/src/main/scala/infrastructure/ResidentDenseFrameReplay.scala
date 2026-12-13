/*
 * ReMoZ | infrastructure | ResidentDenseFrameReplay
 *
 * - Inputs: start (UInt), terminal (FrameResult).
 * - Outputs: out (ByteBeat), lease (Bool).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Publish a successful frame directly from an existing linear byte store.
  * Core and storage owner must agree that accepted producer bytes are written
  * densely at offsets 0..N-1 and survive until the last replayed transfer.
  * No frame-sized RAM is allocated here. Reads return the addressed aligned
  * word one clock later and hold until the next read. Partial words are masked
  * here, never exposing stale high lanes. One owner and one command at a time.
  */
class ResidentDenseFrameReplay(val lanes:Int,val capacityBytes:Int) extends Module {
  require(isPow2(lanes) && lanes>=1 && lanes<=64 && capacityBytes>=2*lanes && capacityBytes%lanes==0)
  private val rw=log2Ceil(capacityBytes/lanes);private val cw=log2Ceil(capacityBytes+1)
  val io=IO(new Bundle {
    val start=Flipped(Decoupled(UInt(16.W)));val in=Flipped(Decoupled(new ByteBeat(lanes)))
    val terminal=Flipped(Decoupled(new FrameResult(1)));val descriptor=Decoupled(new CommittedByteDescriptor)
    val out=Decoupled(new ByteBeat(lanes));val outcome=Decoupled(new CommittedByteOutcome)
    val lease=Output(Bool());val read=Output(Bool());val row=Output(UInt(rw.W));val data=Input(UInt((8*lanes).W))
  })
  private val idle::capture::offer::replay::report::Nil=Enum(5);private val phase=RegInit(idle)
  private val tag=Reg(UInt(16.W));private val count=RegInit(0.U(cw.W));private val ended=RegInit(false.B)
  private val invalid=RegInit(false.B);private val overflow=RegInit(false.B);private val seen=RegInit(false.B)
  private val left=Reg(UInt(cw.W));private val row=RegInit(0.U(rw.W));private val receipt=Reg(new CommittedByteOutcome)
  io.start.ready:=phase===idle;io.in.ready:=phase===capture;io.terminal.ready:=phase===capture
  io.descriptor.valid:=phase===offer;io.descriptor.bits.frameId:=tag;io.descriptor.bits.bytes:=count
  io.outcome.valid:=phase===report;io.outcome.bits:=receipt
  private val beat=io.in.fire;private val b=io.in.bits;private val sum=count+&Mux(beat,b.nBytes,0.U)
  private val tooMany=overflow || sum>capacityBytes.U
  private val malformed=invalid || (beat && (ended || b.nBytes===0.U || b.nBytes>lanes.U || b.frameStart===seen))
  private val finished=ended || (beat && b.frameEnd)
  when(io.start.fire){tag:=io.start.bits;count:=0.U;ended:=false.B;invalid:=false.B;overflow:=false.B;seen:=false.B;phase:=capture}
  when(beat){count:=Mux(tooMany,capacityBytes.U,sum);ended:=finished;invalid:=malformed;overflow:=tooMany;seen:=true.B}
  when(io.terminal.fire){
    val t=io.terminal.bits;val code=WireDefault(t.status)
    when(t.frameId=/=tag){code:=StreamStatus.ProtocolViolation}
    .elsewhen(t.status=/=StreamStatus.Success){code:=t.status}
    .elsewhen(tooMany){code:=StreamStatus.CapacityExceeded}
    .elsewhen(malformed || !finished || sum===0.U){code:=StreamStatus.ProtocolViolation}
    .elsewhen(t.outputBytes(0)=/=sum){code:=StreamStatus.LengthMismatch}
    receipt.frameId:=tag;receipt.status:=code;receipt.producer:=t;receipt.replayedBytes:=0.U
    phase:=Mux(code===StreamStatus.Success,offer,report)
  }
  private val last=left<=lanes.U;private val n=Mux(last,left,lanes.U)
  io.lease:=phase===offer || phase===replay;io.read:=io.descriptor.fire || (io.out.fire && !last)
  io.row:=Mux(io.descriptor.fire,0.U,row+1.U);io.out.valid:=phase===replay
  io.out.bits.frameStart:=row===0.U;io.out.bits.frameEnd:=last;io.out.bits.nBytes:=n
  io.out.bits.data:=VecInit((0 until lanes).map(i=>Mux(i.U<n,io.data(8*i+7,8*i),0.U(8.W)))).asUInt
  when(io.descriptor.fire){phase:=replay;left:=count;row:=0.U}
  when(io.out.fire){when(last){receipt.replayedBytes:=count;phase:=report}.otherwise{left:=left-lanes.U;row:=row+1.U}}
  when(io.outcome.fire){phase:=idle}
}
