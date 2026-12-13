/*
 * ReMoZ | peh | PredictiveEscapeHeaderBuilderSpec
 *
 * - Project only the selected mode's exact metadata.
 * - Reject a stale identity or inconsistent selected cost.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Mode projection, cost revalidation, output reservation, and recovery. */
class PredictiveEscapeHeaderBuilderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "PredictiveEscapeHeaderBuilder"

  private def sendConfig(
      dut: PredictiveEscapeHeaderBuilder,
      frameId: Int = 0x1234,
      errorBound: Int = 3
  ): Unit = {
    dut.io.config.bits.frameId.poke(frameId.U)
    dut.io.config.bits.sampleCount.poke(8.U)
    dut.io.config.bits.errorBound.poke(errorBound.U)
    dut.io.config.bits.restartInterval.poke(4.U)
    dut.io.config.valid.poke(true.B)
    while (!dut.io.config.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.config.valid.poke(false.B)
  }

  private def pokeDecision(
      dut: PredictiveEscapeHeaderBuilder,
      mode: Int,
      selectedBytes: Int,
      frameId: Int = 0x1234
  ): Unit = {
    val decision = dut.io.selected.bits.decision
    decision.frameId.poke(frameId.U)
    decision.mode.poke(mode.U)
    decision.sampleCount.poke(8.U)
    decision.sideCount.poke(2.U)
    decision.leafCount.poke(3.U)
    decision.treeByteCount.poke(8.U)
    decision.entropyBitCount.poke(12.U)
    decision.rawPayloadBytes.poke(16.U)
    decision.fixedPayloadBytes.poke(11.U)
    decision.huffmanPayloadBytes.poke(14.U)
    decision.selectedPayloadBytes.poke(selectedBytes.U)
  }

  private def sendDecision(
      dut: PredictiveEscapeHeaderBuilder,
      mode: Int,
      selectedBytes: Int,
      frameId: Int = 0x1234
  ): Unit = {
    pokeDecision(dut, mode, selectedBytes, frameId)
    dut.io.selected.valid.poke(true.B)
    while (!dut.io.selected.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.selected.valid.poke(false.B)
  }

  it should "project only the selected mode's exact metadata" in {
    test(new PredictiveEscapeHeaderBuilder(
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    )) { dut =>
      dut.io.config.valid.poke(false.B)
      dut.io.selected.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      Seq((0, 16), (1, 11), (2, 14)).foreach {
        case (mode, payloadBytes) =>
          sendConfig(dut)
          sendDecision(dut, mode, payloadBytes)
          dut.io.error.valid.expect(false.B)
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.mode.expect(mode.U)
          dut.io.out.bits.sampleBytes.expect(2.U)
          dut.io.out.bits.frameId.expect(0x1234.U)
          dut.io.out.bits.sampleCount.expect(8.U)
          dut.io.out.bits.errorBound.expect(3.U)
          dut.io.out.bits.restartInterval.expect(4.U)
          dut.io.out.bits.sideCount.expect((if (mode == 0) 0 else 2).U)
          dut.io.out.bits.leafCount.expect((if (mode == 2) 3 else 0).U)
          dut.io.out.bits.treeBytes.expect((if (mode == 2) 8 else 0).U)
          dut.io.out.bits.entropyBitCount.expect(
            (if (mode == 2) 12 else 0).U)
          dut.io.out.bits.payloadByteCount.expect(payloadBytes.U)
          dut.clock.step(2)
          dut.io.out.valid.expect(true.B)
          dut.io.out.ready.poke(true.B)
          dut.clock.step()
          dut.io.out.ready.poke(false.B)
      }
    }
  }

  it should "reject a stale identity or inconsistent selected cost" in {
    test(new PredictiveEscapeHeaderBuilder(
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    )) { dut =>
      dut.io.config.valid.poke(false.B)
      dut.io.selected.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      sendConfig(dut)
      sendDecision(dut, mode = 1, selectedBytes = 12)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      sendConfig(dut)
      sendDecision(dut, mode = 2, selectedBytes = 14, frameId = 0x1235)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject a bad config and recover for the next frame" in {
    test(new PredictiveEscapeHeaderBuilder(
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    )) { dut =>
      dut.io.config.valid.poke(false.B)
      dut.io.selected.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      sendConfig(dut, errorBound = 0)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()

      sendConfig(dut)
      sendDecision(dut, mode = 0, selectedBytes = 16)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.mode.expect(0.U)
    }
  }
}
