/*
 * ReMoZ | peh | PredictiveEscapeEntropyAnalyzerAddressedSpec
 *
 * - Match the reference artifacts and hold them through stalls.
 * - Reject deep corruption without artifacts and recover.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Locks addressed capture, exact artifacts, malformed isolation, and reuse. */
class PredictiveEscapeEntropyAnalyzerAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "PredictiveEscapeEntropyAnalyzerAddressed"

  private val MaxItems = 8
  private val codes = Seq(0, 64, 64, 64, 64, 64, 64, 64)

  private def initialize(
      dut: PredictiveEscapeEntropyAnalyzerAddressed
  ): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def pokeFrame(
      dut: PredictiveEscapeEntropyAnalyzerAddressed,
      frameId: Int,
      corruptSentinel: Boolean = false,
      corruptPadding: Boolean = false
  ): Unit = {
    dut.io.in.bits.frameId.poke(frameId.U)
    dut.io.in.bits.denseCount.poke(
      (if (corruptPadding) codes.size - 1 else codes.size).U)
    dut.io.in.bits.sideCount.poke(1.U)
    dut.io.in.bits.metadata.poke(((BigInt(4) << 32) | 1).U)
    for (index <- 0 until MaxItems) {
      val code = if (corruptPadding && index == 7) 3 else codes(index)
      dut.io.in.bits.denseData(index).poke(code.U)
      dut.io.in.bits.denseNeedsSide(index).poke(
        (index == 0 && !corruptSentinel).B)
      dut.io.in.bits.sideData(index).poke(
        (if (index == 0) 1234 else 0).U)
    }
  }

  private def holdUntilAccepted(
      dut: PredictiveEscapeEntropyAnalyzerAddressed,
      maxCycles: Int = 100
  ): Unit = {
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peekBoolean() && cycles < maxCycles) {
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < maxCycles)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "match the reference artifacts and hold them through stalls" in {
    test(new PredictiveEscapeEntropyAnalyzerAddressed(
      16, signedData = false, MaxItems, MaxItems, 7
    )) { dut =>
      initialize(dut)
      pokeFrame(dut, frameId = 41)
      holdUntilAccepted(dut)

      var cycles = 0
      while (!dut.io.out.valid.peekBoolean() && cycles < 2500) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 2500)
      dut.io.out.bits.frameId.expect(41.U)
      dut.io.out.bits.sampleCount.expect(8.U)
      dut.io.out.bits.sideCount.expect(1.U)
      dut.io.out.bits.entropyBitCount.expect(8.U)
      dut.io.out.bits.codebook.entryCount.expect(2.U)
      dut.io.out.bits.codebook.entries(0).symbol.expect(0.U)
      dut.io.out.bits.codebook.entries(1).symbol.expect(64.U)
      dut.io.out.bits.tree.nodeCount.expect(3.U)

      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.entropyBitCount.expect(8.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject deep corruption without artifacts and recover" in {
    test(new PredictiveEscapeEntropyAnalyzerAddressed(
      16,
      signedData = false,
      MaxItems,
      MaxItems,
      7,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.io.out.ready.poke(true.B)

      for ((sentinel, padding) <- Seq((true, false), (false, true))) {
        pokeFrame(dut, frameId = 50, sentinel, padding)
        dut.io.in.valid.poke(true.B)
        var sawError = false
        var cycles = 0
        while (!sawError && cycles < 100) {
          dut.io.out.valid.expect(false.B)
          if (dut.io.error.valid.peekBoolean()) {
            dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
            sawError = true
          }
          dut.clock.step()
          cycles += 1
        }
        assert(sawError)
        dut.io.in.valid.poke(false.B)
        dut.clock.step()
      }

      pokeFrame(dut, frameId = 51)
      holdUntilAccepted(dut)
      var cycles = 0
      while (!dut.io.out.valid.peekBoolean() && cycles < 2500) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 2500)
      dut.io.out.bits.frameId.expect(51.U)
      dut.io.out.bits.entropyBitCount.expect(8.U)
    }
  }
}
