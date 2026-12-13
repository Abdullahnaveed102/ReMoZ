/*
 * ReMoZ | quantization | Binary32TridiagonalSolveRneSpec
 *
 * - Match the separately rounded Thomas algorithm.
 * - Reject an invalid order and noncontiguous row index.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Exact Thomas-order, framing, malformed-input, and stall checks. */
class Binary32TridiagonalSolveRneSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private final case class Row(a: Float, b: Float, c: Float, d: Float)

  private def solve(rows: Seq[Row]): Seq[Float] = {
    val b = rows.map(_.b).toArray
    val d = rows.map(_.d).toArray
    for (i <- 1 until rows.size) {
      val weight = (rows(i).a / b(i - 1)).toFloat
      b(i) = (b(i) - (weight * rows(i - 1).c).toFloat).toFloat
      d(i) = (d(i) - (weight * d(i - 1)).toFloat).toFloat
    }
    val x = Array.fill(rows.size)(0.0F)
    x(rows.size - 1) = (d.last / b.last).toFloat
    for (i <- rows.size - 2 to 0 by -1) {
      val numerator = (d(i) - (rows(i).c * x(i + 1)).toFloat).toFloat
      x(i) = (numerator / b(i)).toFloat
    }
    x.toSeq
  }

  private def configure(
      dut: Binary32TridiagonalSolveRne,
      order: Int): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.io.cfg.bits.order.poke(order.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendRows(
      dut: Binary32TridiagonalSolveRne,
      rows: Seq[Row]): Unit = {
    rows.zipWithIndex.foreach { case (row, index) =>
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.in.bits.rowIndex.poke(index.U)
      dut.io.in.bits.lowerBits.poke(bits(row.a).U)
      dut.io.in.bits.diagonalBits.poke(bits(row.b).U)
      dut.io.in.bits.upperBits.poke(bits(row.c).U)
      dut.io.in.bits.rhsBits.poke(bits(row.d).U)
      dut.io.in.bits.last.poke((index == rows.size - 1).B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
  }

  behavior of "Binary32TridiagonalSolveRne"

  it should "match the separately rounded Thomas algorithm" in {
    val systems = Seq(
      Seq(
        Row(0.0F, 2.0F, -1.0F, 1.0F),
        Row(-1.0F, 2.0F, -1.0F, 0.0F),
        Row(-1.0F, 2.0F, 0.0F, 1.0F)),
      Seq(
        Row(0.0F, 4.0F, 0.25F, 3.0F),
        Row(-0.5F, 3.5F, 0.75F, -1.0F),
        Row(0.125F, 5.0F, -0.25F, 7.0F),
        Row(0.5F, 2.75F, 0.0F, 2.0F)))
    test(new Binary32TridiagonalSolveRne(8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      systems.zipWithIndex.foreach { case (rows, systemIndex) =>
        configure(dut, rows.size)
        sendRows(dut, rows)
        val expected = solve(rows)
        var outputIndex = 0
        var cycles = 0
        while (outputIndex < rows.size && cycles < 10000) {
          val ready = systemIndex == 0 || cycles % 3 != 1
          dut.io.out.ready.poke(ready.B)
          if (dut.io.out.valid.peek().litToBoolean) {
            dut.io.out.bits.rowIndex.expect(outputIndex.U)
            dut.io.out.bits.valueBits.expect(bits(expected(outputIndex)).U)
            dut.io.out.bits.last.expect((outputIndex == rows.size - 1).B)
            if (ready) outputIndex += 1
          }
          dut.clock.step()
          cycles += 1
        }
        assert(outputIndex == rows.size,
          s"tridiagonal system emitted only $outputIndex values")
      }
    }
  }

  it should "reject an invalid order and noncontiguous row index" in {
    test(new Binary32TridiagonalSolveRne(8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.order.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, 3)
      dut.io.in.bits.rowIndex.poke(1.U)
      dut.io.in.bits.lowerBits.poke(bits(0.0F).U)
      dut.io.in.bits.diagonalBits.poke(bits(2.0F).U)
      dut.io.in.bits.upperBits.poke(bits(-1.0F).U)
      dut.io.in.bits.rhsBits.poke(bits(1.0F).U)
      dut.io.in.bits.last.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
