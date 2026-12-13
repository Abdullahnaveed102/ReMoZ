/*
 * ReMoZ | coding | SparseHuffmanEntropyBitCountSpec
 *
 * - Compute the exact weighted length under output stalls.
 * - Terminate when every entry lane is active.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Verifies exact sparse entropy length, independent input arrival, stalls,
  * malformed-pair rejection, and clean recovery.
  */
class SparseHuffmanEntropyBitCountSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SparseHuffmanEntropyBitCount"

  private val MaxEntries = 4

  private def initialize(
      dut: SparseHuffmanEntropyBitCount
  ): Unit = {
    dut.io.histogram.valid.poke(false.B)
    dut.io.codebook.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def pokeHistogram(
      dut: SparseHuffmanEntropyBitCount,
      frameId: Int,
      symbolCount: Int,
      entries: Seq[(Int, Int)]
  ): Unit = {
    dut.io.histogram.bits.frameId.poke(frameId.U)
    dut.io.histogram.bits.symbolCount.poke(symbolCount.U)
    dut.io.histogram.bits.entryCount.poke(entries.size.U)
    for (index <- 0 until MaxEntries) {
      val (symbol, frequency) =
        if (index < entries.size) entries(index) else (0, 0)
      dut.io.histogram.bits.entries(index).symbol.poke(symbol.U)
      dut.io.histogram.bits.entries(index).frequency.poke(frequency.U)
    }
  }

  private def pokeCodebook(
      dut: SparseHuffmanEntropyBitCount,
      frameId: Int,
      symbolCount: Int,
      entries: Seq[(Int, Int, Int)]
  ): Unit = {
    dut.io.codebook.bits.frameId.poke(frameId.U)
    dut.io.codebook.bits.symbolCount.poke(symbolCount.U)
    dut.io.codebook.bits.entryCount.poke(entries.size.U)
    for (index <- 0 until MaxEntries) {
      val (symbol, code, length) =
        if (index < entries.size) entries(index) else (0, 0, 0)
      dut.io.codebook.bits.entries(index).symbol.poke(symbol.U)
      dut.io.codebook.bits.entries(index).code.poke(code.U)
      dut.io.codebook.bits.entries(index).bitLength.poke(length.U)
    }
  }

  private def offerHistogram(
      dut: SparseHuffmanEntropyBitCount
  ): Unit = {
    dut.io.histogram.valid.poke(true.B)
    while (!dut.io.histogram.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.histogram.valid.poke(false.B)
  }

  private def offerCodebook(
      dut: SparseHuffmanEntropyBitCount
  ): Unit = {
    dut.io.codebook.valid.poke(true.B)
    while (!dut.io.codebook.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.codebook.valid.poke(false.B)
  }

  private def waitForOutput(
      dut: SparseHuffmanEntropyBitCount,
      maximumCycles: Int = 40
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean &&
        cycles < maximumCycles) {
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < maximumCycles, "entropy bit-count output timed out")
  }

  it should "compute the exact weighted length under output stalls" in {
    test(new SparseHuffmanEntropyBitCount(
      symbolBits = 16,
      maxFrameSymbols = 16,
      maxEntries = MaxEntries,
      maxCodeBits = 8
    )) { dut =>
      initialize(dut)
      val histogram = Seq((0, 5), (2, 2), (65535, 1))
      val codebook = Seq((0, 0, 1), (2, 2, 2), (65535, 3, 2))

      // Exercise the independently held inputs in reverse order.
      pokeCodebook(dut, frameId = 9, symbolCount = 8, codebook)
      offerCodebook(dut)
      pokeHistogram(dut, frameId = 9, symbolCount = 8, histogram)
      offerHistogram(dut)

      waitForOutput(dut)
      dut.io.out.bits.frameId.expect(9.U)
      dut.io.out.bits.symbolCount.expect(8.U)
      dut.io.out.bits.entryCount.expect(3.U)
      dut.io.out.bits.bitCount.expect(11.U)

      for (_ <- 0 until 4) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.bitCount.expect(11.U)
        dut.io.histogram.ready.expect(false.B)
        dut.io.codebook.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.histogram.ready.expect(true.B)
      dut.io.codebook.ready.expect(true.B)
    }
  }

  it should "terminate when every entry lane is active" in {
    test(new SparseHuffmanEntropyBitCount(
      symbolBits = 8,
      maxFrameSymbols = 16,
      maxEntries = MaxEntries,
      maxCodeBits = 8
    )) { dut =>
      initialize(dut)
      val histogram = Seq((1, 1), (2, 1), (3, 1), (4, 1))
      val codebook = Seq(
        (1, 0, 2), (2, 1, 2), (3, 2, 2), (4, 3, 2))

      pokeHistogram(dut, frameId = 10, symbolCount = 4, histogram)
      offerHistogram(dut)
      pokeCodebook(dut, frameId = 10, symbolCount = 4, codebook)
      offerCodebook(dut)

      waitForOutput(dut)
      dut.io.out.bits.frameId.expect(10.U)
      dut.io.out.bits.entryCount.expect(MaxEntries.U)
      dut.io.out.bits.bitCount.expect(8.U)
    }
  }

  it should "reject mismatched active symbols and recover for a clean pair" in {
    test(new SparseHuffmanEntropyBitCount(
      symbolBits = 16,
      maxFrameSymbols = 16,
      maxEntries = MaxEntries,
      maxCodeBits = 8
    )) { dut =>
      initialize(dut)
      val histogram = Seq((1, 3), (7, 1))

      pokeHistogram(dut, frameId = 20, symbolCount = 4, histogram)
      offerHistogram(dut)
      pokeCodebook(dut, frameId = 20, symbolCount = 4,
        Seq((1, 0, 1), (8, 1, 1)))
      offerCodebook(dut)

      var sawError = false
      for (_ <- 0 until 12) {
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
          sawError = true
        }
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
      assert(sawError, "mismatched symbol pair was not rejected")

      pokeHistogram(dut, frameId = 21, symbolCount = 4, histogram)
      offerHistogram(dut)
      pokeCodebook(dut, frameId = 21, symbolCount = 4,
        Seq((1, 0, 1), (7, 1, 1)))
      offerCodebook(dut)
      waitForOutput(dut)
      dut.io.out.bits.frameId.expect(21.U)
      dut.io.out.bits.bitCount.expect(4.U)
    }
  }

  it should "reject inconsistent headers and frequency totals" in {
    test(new SparseHuffmanEntropyBitCount(
      symbolBits = 8,
      maxFrameSymbols = 16,
      maxEntries = MaxEntries,
      maxCodeBits = 8
    )) { dut =>
      initialize(dut)

      pokeHistogram(dut, frameId = 30, symbolCount = 5,
        Seq((2, 2), (4, 2)))
      offerHistogram(dut)
      pokeCodebook(dut, frameId = 31, symbolCount = 5,
        Seq((2, 0, 1), (4, 1, 1)))
      offerCodebook(dut)

      var headerError = false
      for (_ <- 0 until 5) {
        headerError ||= dut.io.error.valid.peek().litToBoolean
        dut.clock.step()
      }
      assert(headerError, "frame-identity mismatch was not rejected")

      pokeHistogram(dut, frameId = 32, symbolCount = 5,
        Seq((2, 2), (4, 2)))
      offerHistogram(dut)
      pokeCodebook(dut, frameId = 32, symbolCount = 5,
        Seq((2, 0, 1), (4, 1, 1)))
      offerCodebook(dut)

      var totalError = false
      for (_ <- 0 until 12) {
        totalError ||= dut.io.error.valid.peek().litToBoolean
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
      assert(totalError, "frequency-total mismatch was not rejected")
    }
  }

  it should "reject accumulator-wrap aliases exactly once and recover" in {
    test(new SparseHuffmanEntropyBitCount(
      symbolBits = 8,
      maxFrameSymbols = 16,
      maxEntries = MaxEntries,
      maxCodeBits = 8
    )) { dut =>
      initialize(dut)

      // The first three entries sum to 32 symbols and 256 bits. Before the
      // prefix guard, those values wrapped to zero in the 5-bit and 8-bit
      // accumulators; the final (4, 1-bit) entry then falsely matched both
      // declared totals as four.
      pokeHistogram(dut, frameId = 40, symbolCount = 4,
        Seq((1, 4), (2, 14), (3, 14), (4, 4)))
      offerHistogram(dut)
      pokeCodebook(dut, frameId = 40, symbolCount = 4,
        Seq((1, 128, 8), (2, 129, 8), (3, 130, 8), (4, 0, 1)))
      offerCodebook(dut)

      var errorCount = 0
      for (_ <- 0 until 30) {
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
          errorCount += 1
        }
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
      assert(errorCount == 1,
        s"wrapped malformed pair produced $errorCount errors instead of one")

      val cleanHistogram = Seq((1, 1), (2, 1), (3, 1), (4, 1))
      val cleanCodebook = Seq(
        (1, 0, 2), (2, 1, 2), (3, 2, 2), (4, 3, 2))
      pokeHistogram(dut, frameId = 41, symbolCount = 4, cleanHistogram)
      offerHistogram(dut)
      pokeCodebook(dut, frameId = 41, symbolCount = 4, cleanCodebook)
      offerCodebook(dut)
      waitForOutput(dut)
      dut.io.out.bits.frameId.expect(41.U)
      dut.io.out.bits.bitCount.expect(8.U)
    }
  }

  it should "accept the inclusive maximum legal entropy count" in {
    test(new SparseHuffmanEntropyBitCount(
      symbolBits = 8,
      maxFrameSymbols = 16,
      maxEntries = MaxEntries,
      maxCodeBits = 8
    )) { dut =>
      initialize(dut)
      val histogram = Seq((1, 4), (2, 4), (3, 4), (4, 4))
      val codebook = Seq(
        (1, 0, 8), (2, 1, 8), (3, 2, 8), (4, 3, 8))

      pokeHistogram(dut, frameId = 50, symbolCount = 16, histogram)
      offerHistogram(dut)
      pokeCodebook(dut, frameId = 50, symbolCount = 16, codebook)
      offerCodebook(dut)
      waitForOutput(dut)
      dut.io.out.bits.frameId.expect(50.U)
      dut.io.out.bits.symbolCount.expect(16.U)
      dut.io.out.bits.entryCount.expect(4.U)
      dut.io.out.bits.bitCount.expect(128.U)
    }
  }
}
