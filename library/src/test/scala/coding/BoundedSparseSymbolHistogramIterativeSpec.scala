/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramIterativeSpec
 *
 * - Produce the exact sorted sparse record under reservations.
 * - Report a full distinct dictionary and recover cleanly.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Canonical ordering, delayed capacity, backpressure, and recovery checks. */
class BoundedSparseSymbolHistogramIterativeSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedSparseSymbolHistogramIterative"

  private def configure(
      dut: BoundedSparseSymbolHistogramIterative,
      frameId: Int,
      count: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(count.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def send(
      dut: BoundedSparseSymbolHistogramIterative,
      values: Seq[Int]
  ): Unit = {
    values.zipWithIndex.foreach { case (value, index) =>
      dut.io.in.bits.symbol.poke(value.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
    }
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResultOrError(
      dut: BoundedSparseSymbolHistogramIterative,
      limit: Int = 2000
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean &&
        !dut.io.error.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit,
      "iterative sparse histogram did not complete")
  }

  it should "produce the exact sorted sparse record under reservations" in {
    test(new BoundedSparseSymbolHistogramIterative(
      symbolBits = 8,
      maxFrameSymbols = 16,
      maxEntries = 8
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      val values = Seq(5, 1, 5, 3, 1, 2)
      configure(dut, frameId = 17, values.size)
      send(dut, values)
      waitForResultOrError(dut)

      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.frameId.expect(17.U)
      dut.io.out.bits.symbolCount.expect(values.size.U)
      dut.io.out.bits.entryCount.expect(4.U)
      val expected = Seq((1, 2), (2, 1), (3, 1), (5, 2))
      expected.zipWithIndex.foreach { case ((symbol, frequency), index) =>
        dut.io.out.bits.entries(index).symbol.expect(symbol.U)
        dut.io.out.bits.entries(index).frequency.expect(frequency.U)
      }
      for (index <- expected.size until 8) {
        dut.io.out.bits.entries(index).symbol.expect(0.U)
        dut.io.out.bits.entries(index).frequency.expect(0.U)
      }

      dut.clock.step(5)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.entries(0).symbol.expect(1.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "report a full distinct dictionary and recover cleanly" in {
    test(new BoundedSparseSymbolHistogramIterative(
      symbolBits = 8,
      maxFrameSymbols = 8,
      maxEntries = 3
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      configure(dut, frameId = 21, count = 4)
      send(dut, Seq(1, 2, 3, 4))
      waitForResultOrError(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      configure(dut, frameId = 22, count = 3)
      send(dut, Seq(9, 9, 1))
      waitForResultOrError(dut)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.frameId.expect(22.U)
      dut.io.out.bits.entryCount.expect(2.U)
      dut.io.out.bits.entries(0).symbol.expect(1.U)
      dut.io.out.bits.entries(0).frequency.expect(1.U)
      dut.io.out.bits.entries(1).symbol.expect(9.U)
      dut.io.out.bits.entries(1).frequency.expect(2.U)
    }
  }
}
