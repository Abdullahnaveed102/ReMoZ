/*
 * ReMoZ | characterization | PublicCategoryExactProfileSpec
 *
 * - Schedule UInt16 blocks at the routed 64-sample capacity.
 * - Read the first and last addresses through the routed BRAM harness.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.blocking.BlockScheduler
import modularhwcomp.infrastructure.StoredBitCodecRoundTripController
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat}
import org.scalatest.flatspec.AnyFlatSpec

/** Exercises the exact elaboration capacities used by the added V80 category cases. */
class PublicCategoryExactProfileSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "selected public category characterization profiles"

  it should "schedule UInt16 blocks at the routed 64-sample capacity" in {
    test(new BlockScheduler(sampleBits = 16, maxBlockSize = 64)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(12.U)
      dut.io.cfg.bits.blockSize.poke(64.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      for (index <- 0 until 65) {
        pokeSampleBeat(dut.io.in.bits, index,
          start = index == 0, end = index == 64)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.frameId.expect(12.U)
        dut.io.out.bits.blockIndex.expect((index / 64).U)
        dut.io.out.bits.blockStart.expect((index % 64 == 0).B)
        dut.io.out.bits.blockEnd.expect((index == 63 || index == 64).B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }

  it should "read the first and last addresses through the routed BRAM harness" in {
    test(new AddressedByteStoreQualificationHarness(
      depth = 4096, useBlockRam = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.readEnable.poke(false.B)
        dut.io.readAddress.poke(0.U)
        dut.io.writeEnable.poke(true.B)
        dut.io.writeAddress.poke(0.U)
        dut.io.writeData.poke(0x12.U)
        dut.clock.step()
        dut.io.writeAddress.poke(4095.U)
        dut.io.writeData.poke(0xef.U)
        dut.clock.step()
        dut.io.writeEnable.poke(false.B)
        dut.clock.step()

        def expectRead(address: Int, expected: Int): Unit = {
          dut.io.readAddress.poke(address.U)
          dut.io.readEnable.poke(true.B)
          dut.clock.step()
          dut.io.readEnable.poke(false.B)
          var waited = 0
          while (!dut.io.readValid.peekBoolean() && waited < 8) {
            dut.clock.step()
            waited += 1
          }
          assert(dut.io.readValid.peekBoolean())
          dut.io.readData.expect(expected.U)
          dut.clock.step()
        }

        expectRead(0, 0x12)
        expectRead(4095, 0xef)
      }
  }

  it should "translate the maximum binary16 frame into routed controller byte counts" in {
    test(new StoredBitCodecRoundTripController(ScalarFormat.binary16, 4096)) { dut =>
      dut.io.ingressCfg.ready.poke(false.B)
      dut.io.egressCfg.ready.poke(false.B)
      dut.io.compressorCfg.ready.poke(false.B)
      dut.io.decompressorCfg.ready.poke(false.B)
      dut.io.compressorResult.valid.poke(false.B)
      dut.io.decompressorResult.valid.poke(false.B)
      dut.io.ingressError.valid.poke(false.B)
      dut.io.sourceError.valid.poke(false.B)
      dut.io.parserError.valid.poke(false.B)
      dut.io.sinkError.valid.poke(false.B)
      dut.io.sinkDone.valid.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, frameId = 3, inputItems = 2048,
        sourceItems = 2048, elementBits = 16, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.ingressCfg.valid.expect(true.B)
      dut.io.egressCfg.valid.expect(true.B)
      dut.io.ingressCfg.bits.expectedSamples.expect(2048.U)
      dut.io.egressCfg.bits.expectedSamples.expect(2048.U)
      dut.io.compressorCfg.valid.expect(true.B)
      dut.io.compressorCfg.bits.inputItemCount.expect(4096.U)
      dut.io.compressorCfg.bits.sourceItemCount.expect(4096.U)
      dut.io.decompressorCfg.valid.expect(true.B)
      dut.io.decompressorCfg.bits.sourceItemCount.expect(4096.U)
    }
  }
}
