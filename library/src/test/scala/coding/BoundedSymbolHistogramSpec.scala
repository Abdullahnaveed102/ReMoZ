/*
 * ReMoZ | coding | BoundedSymbolHistogramSpec
 *
 * - Count repeated offset alphabets and hold canonical records.
 * - Reject invalid ranges and markers then accept a clean frame.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies bounded counting, canonical unused lanes, failures, and frame reuse. */
class BoundedSymbolHistogramSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedSymbolHistogram"

  private val MaxFrame = 32
  private val MaxAlphabet = 8

  it should "count repeated offset alphabets and hold canonical records" in {
    test(new BoundedSymbolHistogram(
      symbolBits = 8,
      maxFrameSymbols = MaxFrame,
      maxAlphabetSize = MaxAlphabet
    )) { dut =>
      val random = new Random(0x481570)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      def runFrame(
          frameId: Int,
          offset: Int,
          alphabetSize: Int,
          symbols: Seq[Int]
      ): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.symbolCount.poke(symbols.size.U)
        dut.io.cfg.bits.alphabetOffset.poke(offset.U)
        dut.io.cfg.bits.alphabetSize.poke(alphabetSize.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        symbols.indices.foreach { i =>
          var offered = false
          var fired = false
          while (!fired) {
            if (!offered && random.nextBoolean()) offered = true
            dut.io.in.valid.poke(offered.B)
            dut.io.in.bits.symbol.poke(symbols(i).U)
            dut.io.in.bits.frameStart.poke((i == 0).B)
            dut.io.in.bits.frameEnd.poke((i == symbols.size - 1).B)
            fired =
              offered && dut.io.in.ready.peek().litToBoolean
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
          }
          dut.io.in.valid.poke(false.B)
        }

        while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
        val expected = Array.fill(MaxAlphabet)(0)
        symbols.foreach(symbol => expected(symbol - offset) += 1)

        // A stalled record must remain stable and keep every inactive lane zero.
        for (_ <- 0 until 3) {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.frameId.expect(frameId.U)
          dut.io.out.bits.symbolCount.expect(symbols.size.U)
          dut.io.out.bits.alphabetOffset.expect(offset.U)
          dut.io.out.bits.alphabetSize.expect(alphabetSize.U)
          for (i <- 0 until MaxAlphabet) {
            dut.io.out.bits.frequencies(i).expect(
              (if (i < alphabetSize) expected(i) else 0).U
            )
          }
          dut.clock.step()
        }

        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }

      runFrame(
        frameId = 9,
        offset = 10,
        alphabetSize = 5,
        symbols = Seq(10, 11, 10, 14, 12, 11, 10)
      )
      runFrame(
        frameId = 10,
        offset = 200,
        alphabetSize = 3,
        symbols = Seq(202, 202, 201, 200)
      )
    }
  }

  it should "reject invalid ranges and markers then accept a clean frame" in {
    test(new BoundedSymbolHistogram(
      symbolBits = 8,
      maxFrameSymbols = MaxFrame,
      maxAlphabetSize = MaxAlphabet
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def offerConfig(
          count: Int,
          offset: Int,
          alphabetSize: Int,
          expectError: Boolean
      ): Unit = {
        dut.io.cfg.bits.frameId.poke(1.U)
        dut.io.cfg.bits.symbolCount.poke(count.U)
        dut.io.cfg.bits.alphabetOffset.poke(offset.U)
        dut.io.cfg.bits.alphabetSize.poke(alphabetSize.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.io.error.valid.expect(expectError.B)
        if (expectError) {
          dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
        }
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def offerSymbol(
          symbol: Int,
          start: Boolean,
          end: Boolean,
          expectError: Boolean
      ): Unit = {
        dut.io.in.bits.symbol.poke(symbol.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.error.valid.expect(expectError.B)
        if (expectError) {
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        }
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      offerConfig(count = 0, offset = 0, alphabetSize = 2, expectError = true)
      offerConfig(count = 1, offset = 255, alphabetSize = 2, expectError = true)

      offerConfig(count = 2, offset = 20, alphabetSize = 3, expectError = false)
      offerSymbol(symbol = 19, start = true, end = false, expectError = true)

      offerConfig(count = 2, offset = 20, alphabetSize = 3, expectError = false)
      offerSymbol(symbol = 20, start = false, end = false, expectError = true)

      offerConfig(count = 2, offset = 20, alphabetSize = 3, expectError = false)
      offerSymbol(symbol = 20, start = true, end = false, expectError = false)
      offerSymbol(symbol = 22, start = false, end = true, expectError = false)

      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.frequencies(0).expect(1.U)
      dut.io.out.bits.frequencies(1).expect(0.U)
      dut.io.out.bits.frequencies(2).expect(1.U)
      dut.clock.step()
    }
  }
}
