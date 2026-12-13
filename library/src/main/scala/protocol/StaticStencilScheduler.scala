/*
 * ReMoZ | protocol | StaticStencilScheduler
 *
 * - Input: command (IndexLevelScheduleCommand).
 * - Output: out (StencilScheduleBeat).
 */

package modularhwcomp.blocking

import chisel3._
import chisel3.util.{Decoupled, log2Ceil}
import modularhwcomp.protocol.{
  IndexLevelScheduleCommand,
  StencilScheduleBeat
}

/** One elaboration-time stencil visit. */
final case class StaticStencilVisit(
    address: Int,
    level: Int,
    kernelTag: Int,
    operandAddresses: Seq[Int])

/**
  * Reusable deterministic addressed-stencil scheduler.
  *
  * A schedule supplied at elaboration binds each destination address to one
  * hierarchy level, one caller-defined kernel tag, and an ordered set of source
  * addresses. A command emits the schedule forward or backward while preserving
  * the canonical forward schedule position. The scheduler owns no samples and
  * performs no prediction; it can therefore drive interpolation, filtering,
  * lifting, or other fixed-neighbour addressed transforms.
  *
  * Unused operand-address lanes are canonical zero. Every output field remains
  * stable until accepted, and a new command is accepted only after the previous
  * traversal has completed.
  */
class StaticStencilScheduler(
    val schedule: Seq[StaticStencilVisit],
    val addressSpaceSize: Int,
    val levelCount: Int,
    val maxOperands: Int,
    val kernelTagBits: Int) extends Module {
  require(schedule.size >= 2, "stencil schedule needs at least two visits")
  require(addressSpaceSize >= 2)
  require(levelCount >= 1)
  require(maxOperands >= 1)
  require(kernelTagBits >= 1)
  require(schedule.map(_.address).distinct.size == schedule.size,
    "stencil destination addresses must be unique")
  require(schedule.forall(visit =>
    visit.address >= 0 && visit.address < addressSpaceSize))
  require(schedule.forall(visit =>
    visit.level >= 0 && visit.level < levelCount))
  require(schedule.forall(visit =>
    visit.kernelTag >= 0 && visit.kernelTag < (BigInt(1) << kernelTagBits)))
  require(schedule.forall(visit =>
    visit.operandAddresses.nonEmpty &&
      visit.operandAddresses.size <= maxOperands &&
      visit.operandAddresses.forall(address =>
        address >= 0 && address < addressSpaceSize)))

  private val scheduleLength = schedule.size
  private val positionBits = math.max(1, log2Ceil(scheduleLength))
  private val addressBits = math.max(1, log2Ceil(addressSpaceSize))
  private val levelBits = math.max(1, log2Ceil(levelCount))
  private val operandCountBits = math.max(1, log2Ceil(maxOperands + 1))

  val io = IO(new Bundle {
    val command = Flipped(Decoupled(new IndexLevelScheduleCommand))
    val out = Decoupled(new StencilScheduleBeat(
      scheduleLength, addressSpaceSize, levelCount, maxOperands, kernelTagBits))
  })

  private val addresses =
    VecInit(schedule.map(_.address.U(addressBits.W)))
  private val levels = VecInit(schedule.map(_.level.U(levelBits.W)))
  private val kernelTags =
    VecInit(schedule.map(_.kernelTag.U(kernelTagBits.W)))
  private val operandCounts = VecInit(schedule.map(
    _.operandAddresses.size.U(operandCountBits.W)))
  private val operands = VecInit(schedule.map { visit =>
    VecInit((visit.operandAddresses ++
      Seq.fill(maxOperands - visit.operandAddresses.size)(0))
      .map(_.U(addressBits.W)))
  })

  private val activeReg = RegInit(false.B)
  private val reverseReg = RegInit(false.B)
  private val frameIdReg = RegInit(0.U(16.W))
  private val cursorReg = RegInit(0.U(positionBits.W))
  private val finalPosition = (scheduleLength - 1).U(positionBits.W)
  private val selectedPosition = Mux(
    reverseReg, finalPosition - cursorReg, cursorReg)

  io.command.ready := !activeReg
  io.out.valid := activeReg
  io.out.bits.frameId := frameIdReg
  io.out.bits.schedulePosition := selectedPosition
  io.out.bits.address := addresses(selectedPosition)
  io.out.bits.level := levels(selectedPosition)
  io.out.bits.kernelTag := kernelTags(selectedPosition)
  io.out.bits.operandCount := operandCounts(selectedPosition)
  io.out.bits.operandAddresses := operands(selectedPosition)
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

object EmitStaticStencilScheduler64 extends App {
  val visits = (1 until 64).map(index => StaticStencilVisit(
    address = index,
    level = 0,
    kernelTag = 0,
    operandAddresses = Seq(index - 1)))
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StaticStencilScheduler(visits, 64, 1, 2, 2),
    Array("--target-dir", "build/static_stencil_scheduler64"))
}
