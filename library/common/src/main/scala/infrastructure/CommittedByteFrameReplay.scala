/*
 * ReMoZ | infrastructure | CommittedByteFrameReplay
 *
 * - Inputs: start (UInt), in (ByteBeat), terminal (FrameResult).
 * - Outputs: descriptor (CommittedByteDescriptor), out (ByteBeat), outcome
 *   (CommittedByteOutcome).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, FrameResult, StreamStatus}

/** Descriptor is offered only for a nonempty, completely captured, committed frame. */
class CommittedByteDescriptor extends Bundle {
  val frameId = UInt(16.W)
  val bytes = UInt(64.W)
}

class CommittedByteOutcome extends Bundle {
  val frameId = UInt(16.W)
  val status = StreamStatus()
  val producer = new FrameResult(1)
  val replayedBytes = UInt(64.W)
}

/**
  * Decouple provisional encoder output from irreversible downstream work.
  * Capture ByteBeats, validate the producer terminal/count and framing, then
  * publish a descriptor and replay the original beats. An error publishes no
  * descriptor or bytes. A rejected partial frame need not have an end marker.
  *
  * At most one frame is owned. A final data beat and producer terminal may
  * transfer together. Capacity is measured in beats (not bytes); on overflow we
  * continue accepting and discarding the producer's bytes until its terminal.
  * No RAM read can coincide with a write, and the output holds across stalls.
  * The producer must not send additional bytes after its accepted terminal.
  */
class CommittedByteFrameReplay(val lanes: Int, val capacityBeats: Int) extends Module {
  require(lanes>=1 && lanes<=64 && capacityBeats>=2 && capacityBeats<=(1<<20))
  private val addressBits=log2Ceil(capacityBeats)
  private val countBits=log2Ceil(capacityBeats+1)
  private val byteBits=log2Ceil(capacityBeats*lanes+1)
  val io=IO(new Bundle {
    val start=Flipped(Decoupled(UInt(16.W)))
    val in=Flipped(Decoupled(new ByteBeat(lanes)))
    val terminal=Flipped(Decoupled(new FrameResult(1)))
    val descriptor=Decoupled(new CommittedByteDescriptor)
    val out=Decoupled(new ByteBeat(lanes))
    val outcome=Decoupled(new CommittedByteOutcome)
  })
  private object Phase extends ChiselEnum { val Idle, Capture, Offer, Replay, Report=Value }
  import Phase._
  private val state=RegInit(Idle)
  private val id=Reg(UInt(16.W))
  private val used=RegInit(0.U(countBits.W))
  private val bytes=RegInit(0.U(byteBits.W))
  private val endSeen=RegInit(false.B)
  private val malformed=RegInit(false.B)
  private val overflow=RegInit(false.B)
  private val index=RegInit(0.U(addressBits.W))
  private val receipt=Reg(new CommittedByteOutcome)
  private val mem=Module(new ExplicitBlockRam1R1W(capacityBeats,io.in.bits.getWidth))
  mem.io.clock:=clock
  io.start.ready:=state===Idle
  io.in.ready:=state===Capture
  io.terminal.ready:=state===Capture
  io.descriptor.valid:=state===Offer
  io.descriptor.bits.frameId:=id
  io.descriptor.bits.bytes:=bytes
  io.out.valid:=state===Replay
  io.out.bits:=mem.io.readData.asTypeOf(new ByteBeat(lanes))
  io.outcome.valid:=state===Report
  io.outcome.bits:=receipt

  private val beat=io.in.fire
  private val fits=used<capacityBeats.U
  private val legallen=io.in.bits.nBytes=/=0.U && io.in.bits.nBytes<=lanes.U
  private val bad=malformed || (beat && (!legallen || endSeen || io.in.bits.frameStart=/=(used===0.U)))
  private val full=overflow || (beat && !fits)
  private val wk=beat && fits
  private val n=used+wk.asUInt
  // Only legal captured lanes contribute. A malformed/overflowed frame can
  // never be published, even if its terminal happens to report this count.
  private val size=bytes+Mux(wk && legallen,io.in.bits.nBytes,0.U)
  private val ended=endSeen || (beat && io.in.bits.frameEnd)
  mem.io.writeEnable:=wk
  mem.io.writeAddress:=used(addressBits-1,0)
  mem.io.writeData:=io.in.bits.asUInt

  private val last=(index+&1.U)===used
  mem.io.readEnable:=io.descriptor.fire || (io.out.fire && !last)
  mem.io.readAddress:=Mux(io.descriptor.fire,0.U,index+1.U)
  when(io.start.fire) {
    id:=io.start.bits;used:=0.U;bytes:=0.U;endSeen:=false.B
    malformed:=false.B;overflow:=false.B;state:=Capture
  }
  when(beat) { used:=n;bytes:=size;endSeen:=ended;malformed:=bad;overflow:=full }
  when(io.terminal.fire) {
    val term=io.terminal.bits
    val status=WireDefault(term.status)
    when(term.frameId=/=id) { status:=StreamStatus.ProtocolViolation }
      .elsewhen(term.status=/=StreamStatus.Success) { status:=term.status }
      .elsewhen(full) { status:=StreamStatus.CapacityExceeded }
      .elsewhen(bad || !ended || n===0.U) { status:=StreamStatus.ProtocolViolation }
      .elsewhen(term.outputBytes(0)=/=size) { status:=StreamStatus.LengthMismatch }
    receipt.frameId:=id;receipt.status:=status;receipt.producer:=term
    receipt.replayedBytes:=0.U
    state:=Mux(status===StreamStatus.Success,Offer,Report)
  }
  when(io.descriptor.fire) { index:=0.U;state:=Replay }
  when(io.out.fire) {
    when(last) { receipt.replayedBytes:=bytes;state:=Report }
      .otherwise { index:=index+1.U }
  }
  when(io.outcome.fire) { state:=Idle }
}
