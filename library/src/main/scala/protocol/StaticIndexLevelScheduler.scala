/*
 * ReMoZ | protocol | StaticIndexLevelScheduler
 *
 * - Input: command (IndexLevelScheduleCommand).
 * - Output: out (IndexLevelScheduleBeat).
 */

package modularhwcomp.blocking

import chisel3._
import chisel3.util.{Decoupled, log2Ceil}
import modularhwcomp.protocol.{IndexLevelScheduleBeat, IndexLevelScheduleCommand}

/**
  * Reusable deterministic hierarchical address scheduler.
  *
  * The address permutation and each address's owning level are supplied at
  * elaboration. One command emits the complete schedule in forward or reverse
  * order. The output is fully stallable: address, level, canonical position,
  * frame ID, and markers remain stable until accepted. This primitive owns no
  * sample data and performs no MGARD-specific arithmetic; a transform can use
  * it to drive any addressed store whose items follow a fixed hierarchy.
  */
class StaticIndexLevelScheduler(
    val addressOrder: Seq[Int],
    val owningLevels: Seq[Int]) extends Module {
  require(addressOrder.size >= 2,
    "StaticIndexLevelScheduler needs at least two addresses")
  require(addressOrder.size == owningLevels.size,
    "address and level schedules must have the same length")
  require(addressOrder.sorted == addressOrder.indices,
    "addressOrder must be a permutation of [0,itemCount)")
  require(owningLevels.forall(_ >= 0), "owning levels must be nonnegative")

  val itemCount: Int = addressOrder.size
  val levelCount: Int = owningLevels.max + 1
  private val positionBits = math.max(1, log2Ceil(itemCount))

  val io = IO(new Bundle {
    val command = Flipped(Decoupled(new IndexLevelScheduleCommand))
    val out = Decoupled(new IndexLevelScheduleBeat(itemCount, levelCount))
  })

  private val addresses = VecInit(addressOrder.map(_.U(positionBits.W)))
  private val levels = VecInit(owningLevels.map(_.U(
    math.max(1, log2Ceil(levelCount)).W)))
  private val activeReg = RegInit(false.B)
  private val reverseReg = RegInit(false.B)
  private val frameIdReg = RegInit(0.U(16.W))
  private val cursorReg = RegInit(0.U(positionBits.W))
  private val finalPosition = (itemCount - 1).U(positionBits.W)
  private val selectedPosition = Mux(
    reverseReg, finalPosition - cursorReg, cursorReg)

  io.command.ready := !activeReg
  io.out.valid := activeReg
  io.out.bits.frameId := frameIdReg
  io.out.bits.schedulePosition := selectedPosition
  io.out.bits.address := addresses(selectedPosition)
  io.out.bits.level := levels(selectedPosition)
  io.out.bits.frameStart := cursorReg === 0.U
  io.out.bits.frameEnd := cursorReg === finalPosition

  when(io.command.fire) {
    activeReg := true.B
    reverseReg := io.command.bits.reverse
    frameIdReg := io.command.bits.frameId
    cursorReg := 0.U
  }

  when(io.out.fire) {
    when(cursorReg === finalPosition) {
      activeReg := false.B
      cursorReg := 0.U
    }.otherwise {
      cursorReg := cursorReg + 1.U
    }
  }
}

/** Small generic instance used by standalone timing characterization. */
object EmitStaticIndexLevelScheduler64 extends App {
  val order = (0 until 64)
  val levels = Seq.fill(64)(0)
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StaticIndexLevelScheduler(order, levels),
    Array("--target-dir", "build/static_index_level_scheduler64")
  )
}
