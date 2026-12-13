/*
 * ReMoZ | storage | ResidentByteRangePacker
 *
 * - Inputs: cancel (Bool), command (Bundle).
 * - Outputs: readEnable (Bool), out (ByteBeat).
 */

package modularhwcomp.storage

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.protocol.ByteBeat

/** Replay a validated range of a parent-owned synchronous byte memory through
  * the library BytePacker. No second payload memory. readData is needed only
  * one cycle after readEnable; it need not remain valid when the RAM is idle.
  * An illegal/empty request makes no reads or outputs and returns false.
  * The parent keeps the range stable until status or cancellation. Cancellation
  * cannot roll back output words already accepted by the downstream consumer.
  */
class ResidentByteRangePacker(val capacityBytes: Int, val wordBytes: Int=4) extends Module {
  require(capacityBytes>=2 && capacityBytes<=(1<<20) && wordBytes>=1 && wordBytes<=16)
  private val aw=log2Ceil(capacityBytes)
  // The command can express the first invalid extent even for a power-of-two RAM.
  private val cw=log2Ceil(capacityBytes+2)
  val io=IO(new Bundle {
    val cancel=Input(Bool())
    val command=Flipped(Decoupled(new Bundle { val base=UInt(cw.W);val bytes=UInt(cw.W) }))
    val readEnable=Output(Bool());val address=Output(UInt(aw.W));val readData=Input(UInt(8.W))
    val out=Decoupled(new ByteBeat(wordBytes));val status=Decoupled(Bool())
  })
  private val idle::active::report::Nil=Enum(3)
  private val phase=RegInit(idle);private val ok=RegInit(false.B)
  private val addr=Reg(UInt(aw.W));private val left=Reg(UInt(cw.W))
  private val flight=RegInit(false.B);private val held=RegInit(false.B);private val heldByte=Reg(UInt(8.W))
  private val nextFirst=Reg(Bool());private val first=Reg(Bool());private val last=Reg(Bool())
  private val stop=reset.asBool || io.cancel
  private val pack=withReset(stop){Module(new BytePacker(wordBytes))}
  io.command.ready:=phase===idle && !stop
  io.status.valid:=phase===report && !stop;io.status.bits:=ok
  io.out.valid:=phase===active && !stop && pack.io.out.valid
  io.out.bits:=pack.io.out.bits;pack.io.out.ready:=phase===active && !stop && io.out.ready
  pack.io.in.valid:=phase===active && !stop && (flight || held)
  pack.io.in.bits.data:=Mux(held,heldByte,io.readData)
  pack.io.in.bits.nBytes:=1.U;pack.io.in.bits.frameStart:=first;pack.io.in.bits.frameEnd:=last
  // A stalled RAM response moves into the local byte register. Grant the next
  // read only if there is an empty slot or the current byte actually transfers.
  private val issue=phase===active && !stop && left=/=0.U && (!(flight||held) || pack.io.in.ready)
  io.readEnable:=issue;io.address:=addr
  when(io.cancel) {
    phase:=idle;flight:=false.B;held:=false.B;ok:=false.B
  }.otherwise {
    when(io.command.fire) {
      val b=io.command.bits;val legal=b.bytes=/=0.U && b.base+&b.bytes<=capacityBytes.U
      phase:=Mux(legal,active,report);ok:=legal
      addr:=b.base;left:=b.bytes;nextFirst:=true.B;flight:=false.B;held:=false.B
    }
    when(phase===active) {
      flight:=issue
      when(flight && !pack.io.in.ready){heldByte:=io.readData;held:=true.B}
      when(held && pack.io.in.fire){held:=false.B}
      when(issue){first:=nextFirst;last:=left===1.U;nextFirst:=false.B;addr:=addr+1.U;left:=left-1.U}
      when(io.out.fire && io.out.bits.frameEnd){phase:=report}
    }
    when(io.status.fire){phase:=idle}
  }
}
