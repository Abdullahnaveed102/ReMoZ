/*
 * ReMoZ | lz4 | Lz4StoredBitRoundTripControllerSpec
 *
 * - Translate scalar counts and wait for final sink acceptance.
 * - Reject invalid commands, abort on errors, and recover for empty frames.
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils
import org.scalatest.flatspec.AnyFlatSpec

class Lz4StoredBitRoundTripControllerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4StoredBitRoundTripController"

  private def initialize(dut: Lz4StoredBitRoundTripController): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.ingressCfg.ready.poke(false.B)
    dut.io.egressCfg.ready.poke(false.B)
    dut.io.compressorCfg.ready.poke(false.B)
    dut.io.decompressorCfg.ready.poke(false.B)
    dut.io.ingressError.valid.poke(false.B)
    dut.io.compressorResult.valid.poke(false.B)
    dut.io.decompressorResult.valid.poke(false.B)
    dut.io.sourceError.valid.poke(false.B)
    dut.io.parserError.valid.poke(false.B)
    dut.io.sinkError.valid.poke(false.B)
    dut.io.sinkDone.valid.poke(false.B)
    dut.io.result.ready.poke(false.B)
  }

  private def pokeResult(
      result: FrameResult,
      frameId: Int,
      status: StreamStatus.Type,
      inputItems: BigInt,
      outputItems: BigInt,
      outputBytes: BigInt,
      blockCount: Int
  ): Unit = {
    result.frameId.poke(frameId.U)
    result.status.poke(status)
    result.sourceId.poke(0.U)
    result.inputItems.poke(inputItems.U)
    result.outputItems(0).poke(outputItems.U)
    result.outputBytes(0).poke(outputBytes.U)
    result.blockCount.poke(blockCount.U)
  }

  private def acceptConfig(
      dut: Lz4StoredBitRoundTripController,
      frameId: Int,
      count: Int,
      signed: Boolean = false
  ): Unit = {
    ProtocolTestUtils.pokeCommand(
      dut.io.cfg.bits,
      frameId = frameId,
      inputItems = count,
      sourceItems = count,
      elementBits = dut.scalarFormat.storageBits,
      signed = signed)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def acceptAllCommands(
      dut: Lz4StoredBitRoundTripController
  ): Unit = {
    dut.io.ingressCfg.ready.poke(true.B)
    dut.io.egressCfg.ready.poke(true.B)
    dut.io.compressorCfg.ready.poke(true.B)
    dut.io.decompressorCfg.ready.poke(true.B)
    dut.io.ingressCfg.valid.expect(true.B)
    dut.io.egressCfg.valid.expect(true.B)
    dut.io.compressorCfg.valid.expect(true.B)
    dut.io.decompressorCfg.valid.expect(true.B)
    dut.clock.step()
    dut.io.ingressCfg.ready.poke(false.B)
    dut.io.egressCfg.ready.poke(false.B)
    dut.io.compressorCfg.ready.poke(false.B)
    dut.io.decompressorCfg.ready.poke(false.B)
    dut.io.publicDataEnable.expect(true.B)
  }

  private def completeOneScalarFrame(
      dut: Lz4StoredBitRoundTripController,
      frameId: Int
  ): Unit = {
    acceptConfig(dut, frameId, count = 1)
    acceptAllCommands(dut)

    pokeResult(
      dut.io.compressorResult.bits,
      frameId,
      StreamStatus.Success,
      inputItems = 2,
      outputItems = 25,
      outputBytes = 25,
      blockCount = 1)
    dut.io.compressorResult.valid.poke(true.B)
    dut.clock.step()
    dut.io.compressorResult.valid.poke(false.B)

    pokeResult(
      dut.io.decompressorResult.bits,
      frameId,
      StreamStatus.Success,
      inputItems = 25,
      outputItems = 2,
      outputBytes = 2,
      blockCount = 1)
    dut.io.decompressorResult.valid.poke(true.B)
    dut.clock.step()
    dut.io.decompressorResult.valid.poke(false.B)

    dut.io.sinkDone.bits.acceptedSamples.poke(1.U)
    dut.io.sinkDone.valid.poke(true.B)
    dut.clock.step()
    dut.io.sinkDone.valid.poke(false.B)
    dut.io.result.valid.expect(true.B)
    dut.io.result.bits.status.expect(StreamStatus.Success)
    dut.io.result.bits.frameId.expect(frameId.U)
    dut.io.result.ready.poke(true.B)
    dut.io.ingressClear.expect(true.B)
    dut.io.egressClear.expect(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    dut.io.result.valid.expect(false.B)
  }

  it should "translate scalar counts and wait for final sink acceptance" in {
    test(new Lz4StoredBitRoundTripController(
      ScalarFormat.binary16, maxFrameBytes = 64)) { dut =>
        initialize(dut)
        acceptConfig(dut, frameId = 41, count = 12)

        // The two child commands are retained and can be accepted independently.
        dut.io.compressorCfg.valid.expect(true.B)
        dut.io.compressorCfg.bits.inputCountKnown.expect(true.B)
        dut.io.compressorCfg.bits.inputItemCount.expect(24.U)
        dut.io.compressorCfg.bits.sourceItemCount.expect(24.U)
        dut.io.compressorCfg.bits.elementBits.expect(16.U)
        dut.io.decompressorCfg.valid.expect(true.B)
        dut.io.decompressorCfg.bits.inputCountKnown.expect(false.B)
        dut.io.decompressorCfg.bits.inputItemCount.expect(0.U)
        dut.io.decompressorCfg.bits.sourceItemCount.expect(24.U)

        dut.io.decompressorCfg.ready.poke(true.B)
        dut.clock.step()
        dut.io.decompressorCfg.ready.poke(false.B)
        dut.io.decompressorCfg.valid.expect(false.B)
        dut.io.compressorCfg.valid.expect(true.B)

        dut.io.compressorCfg.ready.poke(true.B)
        dut.io.ingressCfg.valid.expect(true.B)
        dut.io.ingressCfg.bits.expectedSamples.expect(12.U)
        dut.io.egressCfg.valid.expect(true.B)
        dut.io.egressCfg.bits.expectedSamples.expect(12.U)
        dut.io.publicDataEnable.expect(false.B)

        dut.clock.step()
        dut.io.compressorCfg.ready.poke(false.B)
        dut.io.compressorCfg.valid.expect(false.B)

        pokeResult(
          dut.io.compressorResult.bits,
          frameId = 41,
          status = StreamStatus.Success,
          inputItems = 24,
          outputItems = 31,
          outputBytes = 31,
          blockCount = 3)
        dut.io.compressorResult.valid.poke(true.B)
        dut.io.ingressCfg.ready.poke(true.B)
        dut.io.egressCfg.ready.poke(true.B)
        dut.io.compressorResult.ready.expect(true.B)
        dut.clock.step()
        dut.io.compressorResult.valid.poke(false.B)
        dut.io.ingressCfg.ready.poke(false.B)
        dut.io.egressCfg.ready.poke(false.B)
        dut.io.publicDataEnable.expect(true.B)

        pokeResult(
          dut.io.decompressorResult.bits,
          frameId = 41,
          status = StreamStatus.Success,
          inputItems = 31,
          outputItems = 24,
          outputBytes = 24,
          blockCount = 1)
        dut.io.decompressorResult.valid.poke(true.B)
        dut.io.decompressorResult.ready.expect(true.B)
        dut.clock.step()
        dut.io.decompressorResult.valid.poke(false.B)

        // Both byte-domain children are done, but the scalar sink is not.
        dut.io.result.valid.expect(false.B)
        dut.io.sinkDone.bits.acceptedSamples.poke(12.U)
        dut.io.sinkDone.valid.poke(true.B)
        dut.clock.step()
        dut.io.sinkDone.valid.poke(false.B)

        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.frameId.expect(41.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(12.U)
        dut.io.result.bits.outputItems(0).expect(12.U)
        dut.io.result.bits.outputBytes(0).expect(24.U)
        dut.io.result.bits.blockCount.expect(3.U)

        // The terminal result is stable until its consumer accepts it.
        dut.clock.step(3)
        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.blockCount.expect(3.U)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.valid.expect(false.B)
    }
  }

  it should "reject invalid commands, abort on errors, and recover for empty frames" in {
    test(new Lz4StoredBitRoundTripController(
      ScalarFormat.binary16, maxFrameBytes = 64)) { dut =>
        initialize(dut)

        // 33 binary16 scalars exceed the 64-byte physical capacity.
        acceptConfig(dut, frameId = 50, count = 33)
        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
        dut.io.abort.expect(false.B)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)

        acceptConfig(dut, frameId = 51, count = 1)
        dut.io.compressorCfg.ready.poke(true.B)
        dut.io.decompressorCfg.ready.poke(true.B)
        dut.clock.step()
        dut.io.compressorCfg.ready.poke(false.B)
        dut.io.decompressorCfg.ready.poke(false.B)

        dut.io.sourceError.bits.poke(StreamStatus.ProtocolViolation)
        dut.io.sourceError.valid.poke(true.B)
        dut.clock.step()
        dut.io.sourceError.valid.poke(false.B)
        dut.io.abort.expect(true.B)
        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.status.expect(StreamStatus.ProtocolViolation)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)
        dut.io.abort.expect(false.B)

        // An empty frame has no final scalar beat; child completion is enough.
        acceptConfig(dut, frameId = 52, count = 0)
        dut.io.compressorCfg.ready.poke(true.B)
        dut.io.decompressorCfg.ready.poke(true.B)
        dut.clock.step()
        dut.io.compressorCfg.ready.poke(false.B)
        dut.io.decompressorCfg.ready.poke(false.B)

        pokeResult(
          dut.io.compressorResult.bits,
          frameId = 52,
          status = StreamStatus.Success,
          inputItems = 0,
          outputItems = 25,
          outputBytes = 25,
          blockCount = 1)
        pokeResult(
          dut.io.decompressorResult.bits,
          frameId = 52,
          status = StreamStatus.Success,
          inputItems = 25,
          outputItems = 0,
          outputBytes = 0,
          blockCount = 1)
        dut.io.compressorResult.valid.poke(true.B)
        dut.io.decompressorResult.valid.poke(true.B)
        dut.clock.step()
        dut.io.compressorResult.valid.poke(false.B)
        dut.io.decompressorResult.valid.poke(false.B)

        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(0.U)
        dut.io.result.bits.outputItems(0).expect(0.U)
        dut.io.result.bits.outputBytes(0).expect(0.U)
    }
  }

  it should "isolate child metadata mismatches and recover on the next frame" in {
    val cases = Vector(
      ("compressor frame-id mismatch", true),
      ("decompressor block-count mismatch", false)
    )
    cases.zipWithIndex.foreach { case ((label, mismatchCompressor), index) =>
      withClue(s"$label: ") {
        test(new Lz4StoredBitRoundTripController(
          ScalarFormat.binary16, maxFrameBytes = 64)) { dut =>
            initialize(dut)
            val frameId = 60 + index * 10
            acceptConfig(dut, frameId, count = 1)
            acceptAllCommands(dut)

            if (mismatchCompressor) {
              pokeResult(
                dut.io.compressorResult.bits,
                frameId = frameId + 1,
                status = StreamStatus.Success,
                inputItems = 2,
                outputItems = 25,
                outputBytes = 25,
                blockCount = 1)
              dut.io.compressorResult.valid.poke(true.B)
            } else {
              pokeResult(
                dut.io.compressorResult.bits,
                frameId,
                StreamStatus.Success,
                inputItems = 2,
                outputItems = 25,
                outputBytes = 25,
                blockCount = 1)
              dut.io.compressorResult.valid.poke(true.B)
              dut.clock.step()
              dut.io.compressorResult.valid.poke(false.B)

              pokeResult(
                dut.io.decompressorResult.bits,
                frameId,
                StreamStatus.Success,
                inputItems = 25,
                outputItems = 2,
                outputBytes = 2,
                blockCount = 2)
              dut.io.decompressorResult.valid.poke(true.B)
            }

            // A malformed success result closes public traffic combinationally.
            dut.io.publicDataEnable.expect(false.B)
            dut.io.result.valid.expect(false.B)
            dut.clock.step()
            dut.io.compressorResult.valid.poke(false.B)
            dut.io.decompressorResult.valid.poke(false.B)

            for (stallCycle <- 0 until 3) {
              dut.io.result.valid.expect(true.B)
              dut.io.result.bits.frameId.expect(frameId.U)
              dut.io.result.bits.status.expect(StreamStatus.LengthMismatch)
              dut.io.result.bits.inputItems.expect(1.U)
              dut.io.result.bits.outputItems(0).expect(0.U)
              dut.io.result.bits.outputBytes(0).expect(0.U)
              dut.io.result.bits.blockCount.expect(0.U)
              dut.io.publicDataEnable.expect(false.B)
              dut.io.abort.expect((stallCycle == 0).B)
              dut.clock.step()
            }

            dut.io.result.ready.poke(true.B)
            dut.io.ingressClear.expect(true.B)
            dut.io.egressClear.expect(true.B)
            dut.clock.step()
            dut.io.result.ready.poke(false.B)
            dut.io.result.valid.expect(false.B)
            dut.io.ingressClear.expect(false.B)
            dut.io.egressClear.expect(false.B)

            completeOneScalarFrame(dut, frameId + 2)
        }
      }
    }
  }

  it should "require signed public commands while keeping LZ4 child commands unsigned" in {
    val signedFormats = Vector(
      ScalarFormat.SInt(16),
      ScalarFormat.Fixed(16, 8, signed = true)
    )
    signedFormats.zipWithIndex.foreach { case (format, index) =>
      withClue(s"${format.canonicalName}: ") {
        test(new Lz4StoredBitRoundTripController(
          format, maxFrameBytes = 64)) { dut =>
            initialize(dut)
            val frameId = 90 + index * 2

            // False is independently rejected for both signed semantic classes.
            acceptConfig(dut, frameId, count = 1, signed = false)
            dut.io.result.valid.expect(true.B)
            dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
            dut.io.result.ready.poke(true.B)
            dut.io.ingressClear.expect(true.B)
            dut.io.egressClear.expect(true.B)
            dut.clock.step()
            dut.io.result.ready.poke(false.B)

            // True is accepted publicly, but both byte-domain children stay unsigned.
            acceptConfig(dut, frameId + 1, count = 1, signed = true)
            dut.io.result.valid.expect(false.B)
            dut.io.compressorCfg.valid.expect(true.B)
            dut.io.compressorCfg.bits.signedData.expect(false.B)
            dut.io.decompressorCfg.valid.expect(true.B)
            dut.io.decompressorCfg.bits.signedData.expect(false.B)
            dut.io.compressorCfg.bits.elementBits.expect(16.U)
            dut.io.decompressorCfg.bits.elementBits.expect(16.U)
        }
      }
    }
  }
}
