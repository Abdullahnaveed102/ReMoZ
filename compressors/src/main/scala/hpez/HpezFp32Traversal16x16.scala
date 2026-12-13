/*
 * ReMoZ | hpez | HpezFp32Traversal16x16
 *
 * - Input: command (IndexLevelScheduleCommand).
 * - Output: out (HpezFp32TraversalVisit16x16).
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util.Decoupled
import modularhwcomp.blocking.{StaticStencilScheduler, StaticStencilVisit}
import modularhwcomp.protocol.IndexLevelScheduleCommand

/** One exact visit in the fixed HPEZ FP32 Q2 16x16 traversal. */
final class HpezFp32TraversalVisit16x16 extends Bundle {
  val frameId = UInt(16.W)
  val schedulePosition = UInt(8.W)
  val address = UInt(8.W)
  val level = UInt(3.W)
  val kind = HpezBinary32InterpolationKind()
  val operandCount = UInt(3.W)
  val operandAddresses = Vec(6, UInt(8.W))
  val frameStart = Bool()
  val frameEnd = Bool()
}

/** Exact elaboration-time schedule derived from QoZ/HPEZ 2.0 Q2. */
object HpezFp32Q2Schedule16x16 {
  import HpezBinary32InterpolationKind._

  private val Side = 16

  private def tag(kind: HpezBinary32InterpolationKind.Type): Int =
    kind.litValue.toInt

  private def address(
      direction: Int,
      position: Int,
      other: Int,
      stride: Int): Int = {
    val coordinate = position * stride
    if (direction == 0) coordinate * Side + other
    else other * Side + coordinate
  }

  private def visit(
      direction: Int,
      position: Int,
      other: Int,
      stride: Int,
      level: Int,
      kind: HpezBinary32InterpolationKind.Type,
      operandPositions: Seq[Int]): StaticStencilVisit =
    StaticStencilVisit(
      address(direction, position, other, stride),
      level,
      tag(kind),
      operandPositions.map(address(direction, _, other, stride)))

  private def phase(
      direction: Int,
      positions: Seq[Int],
      others: Seq[Int],
      stride: Int,
      level: Int,
      kind: HpezBinary32InterpolationKind.Type,
      operands: Int => Seq[Int]): Seq[StaticStencilVisit] = {
    val coordinates =
      if (direction == 0)
        positions.flatMap(position => others.map(position -> _))
      else
        others.flatMap(other => positions.map(_ -> other))
    coordinates.map { case (position, other) =>
      visit(direction, position, other, stride, level, kind,
        operands(position))
    }
  }

  private def linearDirection(
      direction: Int,
      stride: Int,
      level: Int,
      others: Seq[Int]): Seq[StaticStencilVisit] = {
    val n = (Side - 1) / stride + 1
    val interior = (1 until (n - 1) by 2).toVector
    val middle = phase(direction, interior, others, stride, level, Linear,
      position => Seq(position - 1, position + 1))
    if (n % 2 != 0) middle
    else {
      val position = n - 1
      val (kind, operands) =
        if (n < 3) CopyLeft -> Seq(position - 1)
        else Lorenzo -> Seq(position - 2, position - 1)
      middle ++ phase(direction, Seq(position), others, stride, level,
        kind, _ => operands)
    }
  }

  private def cubicAdjacentDirection(
      direction: Int,
      stride: Int,
      level: Int,
      others: Seq[Int]): Seq[StaticStencilVisit] = {
    val n = (Side - 1) / stride + 1
    val regularPositions = (5 until math.max(5, n - 3) by 4).toVector
    val regular = phase(
      direction, regularPositions, others, stride, level, CubicNatural,
      position => Seq(position - 3, position - 1,
        position + 1, position + 3))

    val boundaryPositions = {
      if (n <= 4) Vector(1)
      else {
        val first = Vector(1)
        val remainder = if (n % 4 == 0) 4 else n % 4
        if (remainder != 1) first :+ (n + 1 - remainder) else first
      }
    }
    val boundary = boundaryPositions.flatMap { position =>
      val (kind, operands) =
        if (position > 3) {
          if (position + 3 < n)
            CubicNatural -> Seq(
              position - 3, position - 1, position + 1, position + 3)
          else if (position + 1 < n)
            QuadraticBack -> Seq(position - 3, position - 1, position + 1)
          else
            LinearExtrapolate -> Seq(position - 3, position - 1)
        } else {
          if (position + 3 < n)
            QuadraticFront -> Seq(position - 1, position + 1, position + 3)
          else if (position + 1 < n)
            Linear -> Seq(position - 1, position + 1)
          else
            CopyLeft -> Seq(position - 1)
        }
      phase(direction, Seq(position), others, stride, level,
        kind, _ => operands)
    }

    val adjacentPositions = (3 until math.max(3, n - 3) by 4).toVector
    val adjacent = phase(
      direction, adjacentPositions, others, stride, level,
      CubicAdjacentNatural,
      position => Seq(position - 3, position - 2, position - 1,
        position + 1, position + 2, position + 3))

    val remainder = n % 4
    val tail =
      if (remainder == 3 || n <= remainder + 1) Vector.empty
      else {
        val position = n - 1 - remainder
        val (kind, operands) =
          if (position > 3) {
            if (position + 3 < n)
              CubicAdjacentTailNatural -> Seq(
                position - 3, position - 2, position - 1,
                position + 1, position + 3)
            else if (position + 1 < n)
              QuadraticBackAdjacent -> Seq(
                position - 2, position - 1, position + 1)
            else
              Lorenzo -> Seq(position - 2, position - 1)
          } else {
            if (position + 3 < n)
              QuadraticFront -> Seq(
                position - 1, position + 1, position + 3)
            else if (position + 1 < n)
              Linear -> Seq(position - 1, position + 1)
            else
              CopyLeft -> Seq(position - 1)
          }
        phase(direction, Seq(position), others, stride, level,
          kind, _ => operands)
      }

    regular ++ boundary ++ adjacent ++ tail
  }

  val visits: Seq[StaticStencilVisit] = (4 to 1 by -1).flatMap { level =>
    val stride = 1 << (level - 1)
    val firstOthers = (0 until Side by (2 * stride)).toVector
    val secondOthers = (0 until Side by stride).toVector
    if (level > 1)
      linearDirection(0, stride, level, firstOthers) ++
        linearDirection(1, stride, level, secondOthers)
    else
      cubicAdjacentDirection(0, stride, level, firstOthers) ++
        cubicAdjacentDirection(1, stride, level, secondOthers)
  }

  require(visits.size == 255,
    s"HPEZ Q2 16x16 must visit 255 non-anchor samples, got ${visits.size}")
  require(visits.map(_.address).toSet == (1 until 256).toSet,
    "HPEZ Q2 16x16 schedule must visit every non-anchor sample exactly once")
}

/**
  * Family wrapper for the official HPEZ Q2 16x16 FP32 visit order.
  *
  * HPEZ owns the fixed level metadata and interpretation of each kernel tag.
  * The actual state machine, reverse traversal option, markers, and canonical
  * inactive operand lanes are supplied by the generic static stencil scheduler.
  * Compression and reconstruction both use forward order; reverse order is
  * retained as a reusable scheduler capability, not as HPEZ codec semantics.
  */
class HpezFp32Traversal16x16 extends Module {
  val io = IO(new Bundle {
    val command = Flipped(Decoupled(new IndexLevelScheduleCommand))
    val out = Decoupled(new HpezFp32TraversalVisit16x16)
  })

  private val scheduler = Module(new StaticStencilScheduler(
    HpezFp32Q2Schedule16x16.visits,
    addressSpaceSize = 256,
    levelCount = 5,
    maxOperands = 6,
    kernelTagBits = 4))

  scheduler.io.command <> io.command
  io.out.valid := scheduler.io.out.valid
  scheduler.io.out.ready := io.out.ready
  io.out.bits.frameId := scheduler.io.out.bits.frameId
  io.out.bits.schedulePosition := scheduler.io.out.bits.schedulePosition
  io.out.bits.address := scheduler.io.out.bits.address
  io.out.bits.level := scheduler.io.out.bits.level
  io.out.bits.kind := scheduler.io.out.bits.kernelTag
    .asTypeOf(HpezBinary32InterpolationKind())
  io.out.bits.operandCount := scheduler.io.out.bits.operandCount
  io.out.bits.operandAddresses := scheduler.io.out.bits.operandAddresses
  io.out.bits.frameStart := scheduler.io.out.bits.frameStart
  io.out.bits.frameEnd := scheduler.io.out.bits.frameEnd
}

object EmitHpezFp32Traversal16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32Traversal16x16,
    Array("--target-dir", "build/hpez_fp32_traversal16x16"))
}
