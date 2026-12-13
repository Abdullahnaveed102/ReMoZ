/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramStreamedBlockRamSpec
 *
 * - Produce the exact sorted histogram under output stalls.
 * - Use the one-symbol rule and support exact dictionary capacity.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Verifies that the timing-oriented BRAM implementation preserves the exact
  * sorted-histogram contract, including stable output under backpressure and
  * clean recovery after bounded-capacity and marker failures.
  */
class BoundedSparseSymbolHistogramStreamedBlockRamSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  behavior of "BoundedSparseSymbolHistogramStreamedBlockRam"

  private def initialize(
      dut: BoundedSparseSymbolHistogramStreamedBlockRam
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.summary.ready.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def configure(
      dut: BoundedSparseSymbolHistogramStreamedBlockRam,
      frameId: Int,
      symbolCount: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(symbolCount.U)
    dut.io.cfg.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    cycles should be < 100
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def send(
      dut: BoundedSparseSymbolHistogramStreamedBlockRam,
      values: Seq[Int],
      malformedFirst: Boolean = false
  ): Unit = {
    values.zipWithIndex.foreach { case (value, index) =>
      dut.io.in.bits.symbol.poke(value.U)
      dut.io.in.bits.frameStart.poke(
        ((index == 0) && !malformedFirst).B)
      dut.io.in.bits.frameEnd.poke((index + 1 == values.size).B)
      dut.io.in.valid.poke(true.B)
      var cycles = 0
      while (!dut.io.in.ready.peek().litToBoolean && cycles < 5000) {
        dut.clock.step()
        cycles += 1
      }
      cycles should be < 5000
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      if (malformedFirst) return
    }
  }

  private def waitForResult(
      dut: BoundedSparseSymbolHistogramStreamedBlockRam,
      limit: Int = 10000
  ): Unit = {
    var cycles = 0
    while (!dut.io.summary.valid.peek().litToBoolean &&
        !dut.io.error.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    cycles should be < limit
  }

  private def consume(
      dut: BoundedSparseSymbolHistogramStreamedBlockRam,
      expected: Seq[(Int, Int)]
  ): Unit = {
    dut.io.summary.ready.poke(true.B)
    dut.clock.step()
    dut.io.summary.ready.poke(false.B)
    expected.zipWithIndex.foreach { case ((symbol, frequency), index) =>
      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      cycles should be < 100
      dut.io.out.bits.index.expect(index.U)
      dut.io.out.bits.entry.symbol.expect(symbol.U)
      dut.io.out.bits.entry.frequency.expect(frequency.U)
      dut.io.out.bits.frameStart.expect((index == 0).B)
      dut.io.out.bits.frameEnd.expect((index + 1 == expected.size).B)
      dut.clock.step(index + 1)
      dut.io.out.bits.index.expect(index.U)
      dut.io.out.bits.entry.symbol.expect(symbol.U)
      dut.io.out.bits.entry.frequency.expect(frequency.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
    }
  }

  it should "produce the exact sorted histogram under output stalls" in {
    test(new BoundedSparseSymbolHistogramStreamedBlockRam(
      symbolBits = 8,
      maxFrameSymbols = 16,
      maxEntries = 8
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      configure(dut, frameId = 17, symbolCount = 6)
      send(dut, Seq(5, 1, 5, 3, 1, 2))
      waitForResult(dut)
      dut.io.error.valid.expect(false.B)
      dut.io.summary.bits.frameId.expect(17.U)
      dut.io.summary.bits.symbolCount.expect(6.U)
      dut.io.summary.bits.entryCount.expect(4.U)
      dut.io.summary.bits.symbolOffset.expect(1.U)
      dut.io.summary.bits.stateNum.expect(6.U)
      dut.clock.step(3)
      dut.io.summary.valid.expect(true.B)
      consume(dut, Seq((1, 2), (2, 1), (3, 1), (5, 2)))
      dut.io.busy.expect(false.B)
    }
  }

  it should "use the one-symbol rule and support exact dictionary capacity" in {
    test(new BoundedSparseSymbolHistogramStreamedBlockRam(
      symbolBits = 4,
      maxFrameSymbols = 8,
      maxEntries = 4
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      configure(dut, frameId = 24, symbolCount = 4)
      send(dut, Seq(7, 1, 5, 3))
      waitForResult(dut)
      dut.io.summary.bits.entryCount.expect(4.U)
      dut.io.summary.bits.symbolOffset.expect(1.U)
      dut.io.summary.bits.stateNum.expect(8.U)
      consume(dut, Seq((1, 1), (3, 1), (5, 1), (7, 1)))

      configure(dut, frameId = 25, symbolCount = 3)
      send(dut, Seq(6, 6, 6))
      waitForResult(dut)
      dut.io.summary.bits.entryCount.expect(1.U)
      dut.io.summary.bits.symbolOffset.expect(6.U)
      dut.io.summary.bits.stateNum.expect(2.U)
      consume(dut, Seq((6, 3)))
    }
  }

  it should "report malformed and over-capacity frames then recover" in {
    test(new BoundedSparseSymbolHistogramStreamedBlockRam(
      symbolBits = 8,
      maxFrameSymbols = 8,
      maxEntries = 3
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      configure(dut, frameId = 20, symbolCount = 0)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()

      configure(dut, frameId = 21, symbolCount = 4)
      send(dut, Seq(1, 2, 3, 4))
      waitForResult(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.clock.step()

      configure(dut, frameId = 22, symbolCount = 1)
      send(dut, Seq(4), malformedFirst = true)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      configure(dut, frameId = 23, symbolCount = 3)
      send(dut, Seq(9, 9, 1))
      waitForResult(dut)
      dut.io.summary.bits.frameId.expect(23.U)
      consume(dut, Seq((1, 1), (9, 2)))
      dut.io.busy.expect(false.B)
    }
  }

  it should "separate RAM scan shift and frequency updates across repeated epochs" in {
    test(new BoundedSparseSymbolHistogramStreamedBlockRam(
      symbolBits = 8,
      maxFrameSymbols = 32,
      maxEntries = 5
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      // Descending insertions force every shift position; repeated symbols
      // force read-modify-write of the first, middle and final occupied entry.
      // Five entries is deliberately not a power of two.
      val frames = Seq(
        Seq.fill(32)(7),
        Seq.fill(6)(Seq(9, 7, 5, 3, 1)).flatten,
        Seq.fill(6)(Seq(1, 3, 5, 7, 9)).flatten,
        Seq.fill(32)(2))
      frames.zipWithIndex.foreach { case (values, epoch) =>
        configure(dut, frameId = 100 + epoch, symbolCount = values.size)
        send(dut, values)
        waitForResult(dut)
        dut.io.error.valid.expect(false.B)
        val expected = values.groupBy(identity).toSeq.sortBy(_._1)
          .map { case (symbol, occurrences) => (symbol, occurrences.size) }
        dut.io.summary.bits.frameId.expect((100 + epoch).U)
        dut.io.summary.bits.entryCount.expect(expected.size.U)
        dut.io.summary.bits.symbolCount.expect(values.size.U)
        dut.clock.step(4)
        consume(dut, expected)
        dut.io.busy.expect(false.B)
      }

      // Reset during the first RAM read of an unfinished frame must discard
      // scheduling state. A fresh frame clears retained memory before reuse.
      configure(dut, frameId = 200, symbolCount = 8)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.symbol.poke(4.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      var waited = 0
      while (!dut.io.in.ready.peek().litToBoolean && waited < 100) {
        dut.clock.step()
        waited += 1
      }
      assert(waited < 100)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step(2)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.symbol.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step() // sScanIssue: read the first committed entry
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      initialize(dut)
      configure(dut, frameId = 201, symbolCount = 4)
      send(dut, Seq(8, 8, 1, 1))
      waitForResult(dut)
      dut.io.error.valid.expect(false.B)
      consume(dut, Seq((1, 2), (8, 2)))
      dut.io.busy.expect(false.B)
    }
  }
}
