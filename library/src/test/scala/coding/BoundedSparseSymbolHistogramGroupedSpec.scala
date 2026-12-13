/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramGroupedSpec
 *
 * - Produce the exact canonical record across lookup groups and stalls.
 * - Keep group-zero repeats at an exact two-cycle acceptance interval.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

class BoundedSparseSymbolHistogramGroupedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedSparseSymbolHistogramGrouped"

  private def expected(values: Seq[Int]): Seq[(Int, Int)] =
    values.groupBy(identity).toSeq
      .map { case (symbol, occurrences) => symbol -> occurrences.size }
      .sortBy(_._1)

  private def initialize(dut: BoundedSparseSymbolHistogramGrouped): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def configure(
      dut: BoundedSparseSymbolHistogramGrouped,
      frameId: Int,
      count: Int
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(count.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def send(
      dut: BoundedSparseSymbolHistogramGrouped,
      values: Seq[Int]
  ): Seq[Int] = {
    var cycle = 0
    val fires = scala.collection.mutable.ArrayBuffer.empty[Int]
    values.zipWithIndex.foreach { case (value, index) =>
      dut.io.in.bits.symbol.poke(value.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycle += 1
      }
      fires += cycle
      dut.clock.step()
      cycle += 1
    }
    dut.io.in.valid.poke(false.B)
    fires.toSeq
  }

  it should "produce the exact canonical record across lookup groups and stalls" in {
    test(new BoundedSparseSymbolHistogramGrouped(
      symbolBits = 8,
      maxFrameSymbols = 16,
      maxEntries = 8,
      groupSize = 2
    )) { dut =>
      initialize(dut)
      val values = Seq(9, 1, 5, 1, 9, 5, 7, 3, 7, 3, 1, 9)
      configure(dut, frameId = 71, count = values.size)
      send(dut, values)

      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      val oracle = expected(values)
      dut.io.out.bits.frameId.expect(71.U)
      dut.io.out.bits.symbolCount.expect(values.size.U)
      dut.io.out.bits.entryCount.expect(oracle.size.U)
      oracle.zipWithIndex.foreach { case ((symbol, frequency), index) =>
        dut.io.out.bits.entries(index).symbol.expect(symbol.U)
        dut.io.out.bits.entries(index).frequency.expect(frequency.U)
      }
      for (index <- oracle.size until 8) {
        dut.io.out.bits.entries(index).symbol.expect(0.U)
        dut.io.out.bits.entries(index).frequency.expect(0.U)
      }

      // The whole record is reserved and stable until retirement.
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.frameId.expect(71.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "keep group-zero repeats at an exact two-cycle acceptance interval" in {
    test(new BoundedSparseSymbolHistogramGrouped(
      symbolBits = 8,
      maxFrameSymbols = 8,
      maxEntries = 4,
      groupSize = 2
    )) { dut =>
      initialize(dut)
      val values = Seq.fill(8)(3)
      configure(dut, frameId = 72, count = values.size)
      val fires = send(dut, values)
      assert(fires.sliding(2).forall(pair => pair(1) - pair(0) == 2))
      dut.io.out.ready.poke(true.B)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.entryCount.expect(1.U)
      dut.io.out.bits.entries(0).symbol.expect(3.U)
      dut.io.out.bits.entries(0).frequency.expect(8.U)
      dut.clock.step()
    }
  }

  it should "report capacity and marker errors then accept a clean frame" in {
    test(new BoundedSparseSymbolHistogramGrouped(
      symbolBits = 8,
      maxFrameSymbols = 8,
      maxEntries = 4,
      groupSize = 2
    )) { dut =>
      initialize(dut)
      configure(dut, frameId = 73, count = 5)
      send(dut, Seq(1, 2, 3, 4, 5))
      var capacitySeen = false
      var cycles = 0
      while (!capacitySeen && cycles < 100) {
        capacitySeen = dut.io.error.valid.peek().litToBoolean
        if (!capacitySeen) dut.clock.step()
        cycles += 1
      }
      assert(capacitySeen)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.io.out.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, frameId = 74, count = 1)
      dut.io.in.bits.symbol.poke(7.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, frameId = 75, count = 1)
      send(dut, Seq(255))
      dut.io.out.ready.poke(true.B)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.frameId.expect(75.U)
      dut.io.out.bits.entryCount.expect(1.U)
      dut.io.out.bits.entries(0).symbol.expect(255.U)
      dut.io.out.bits.entries(0).frequency.expect(1.U)
    }
  }

  it should "match a software histogram over deterministic multi-group frames" in {
    test(new BoundedSparseSymbolHistogramGrouped(
      symbolBits = 8,
      maxFrameSymbols = 64,
      maxEntries = 16,
      groupSize = 4
    )) { dut =>
      initialize(dut)
      val random = new scala.util.Random(0x47524f55L)

      for (frame <- 0 until 20) {
        val symbolPool = random.shuffle((0 until 16).map(_ * 11 + 3))
          .take(1 + random.nextInt(16))
        val count = 1 + random.nextInt(64)
        val values = Seq.fill(count)(symbolPool(random.nextInt(symbolPool.size)))
        val oracle = expected(values)

        configure(dut, frameId = 100 + frame, count = values.size)
        send(dut, values)
        while (!dut.io.out.valid.peek().litToBoolean) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }

        dut.io.out.bits.frameId.expect((100 + frame).U)
        dut.io.out.bits.symbolCount.expect(values.size.U)
        dut.io.out.bits.entryCount.expect(oracle.size.U)
        oracle.zipWithIndex.foreach { case ((symbol, frequency), index) =>
          dut.io.out.bits.entries(index).symbol.expect(symbol.U)
          dut.io.out.bits.entries(index).frequency.expect(frequency.U)
        }
        for (index <- oracle.size until 16) {
          dut.io.out.bits.entries(index).symbol.expect(0.U)
          dut.io.out.bits.entries(index).frequency.expect(0.U)
        }

        // Vary the retirement stall while requiring the held record to remain
        // valid; the next configuration must not be accepted prematurely.
        val holdCycles = frame % 4
        if (holdCycles > 0) dut.clock.step(holdCycles)
        dut.io.out.valid.expect(true.B)
        dut.io.cfg.ready.expect(false.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }
}
