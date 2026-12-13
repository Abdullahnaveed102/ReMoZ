/*
 * ReMoZ | shared / deltavarint | DeltaVarIntMultiFrameSpec
 *
 * - Clear predictor and codec state across deterministic randomized frames.
 */

package modularhwcomp.pipelines.deltavarint

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Stresses frame-state reset over directed and deterministic random frames. */
class DeltaVarIntMultiFrameSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "DeltaVarInt repeated-frame lifecycle"

  it should "clear predictor and codec state across deterministic randomized frames" in {
    test(new DeltaVarIntRoundTripHarness(sampleBits = 32, busBytes = 4)) { dut =>
      val random = new Random(0x5eed1234)
      val directed = Seq(
        Seq[BigInt](0),
        Seq.fill[BigInt](9)(12345),
        Seq[BigInt](Int.MinValue, Int.MaxValue, Int.MinValue, 0)
      )
      val randomFrames = Seq.tabulate(8) { frame =>
        Seq.fill(1 + frame * 3)(BigInt(random.nextInt()))
      }
      val frames = directed ++ randomFrames

      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)

      frames.zipWithIndex.foreach { case (samples, frameIndex) =>
        var waitCycles = 0
        while ((!dut.io.compressorCfg.ready.peek().litToBoolean ||
                !dut.io.decompressorCfg.ready.peek().litToBoolean) && waitCycles < 100) {
          dut.clock.step()
          waitCycles += 1
        }
        assert(waitCycles < 100, s"frame $frameIndex never became configurable")

        val frameId = 100 + frameIndex
        pokeCommand(dut.io.compressorCfg.bits, frameId, samples.size, samples.size,
          elementBits = 32, signed = true)
        pokeCommand(dut.io.decompressorCfg.bits, frameId, 0, samples.size,
          elementBits = 32, signed = true)
        dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
        dut.io.compressorCfg.valid.poke(true.B)
        dut.io.decompressorCfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.compressorCfg.valid.poke(false.B)
        dut.io.decompressorCfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[BigInt]
        var sendIndex = 0
        var holding = false
        var cycles = 0

        while (observed.size < samples.size && cycles < 20000) {
          if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
          if (holding) {
            pokeSampleBeat(
              dut.io.in.bits,
              signedBits(samples(sendIndex), 32),
              start = sendIndex == 0,
              end = sendIndex == samples.size - 1
            )
            dut.io.in.valid.poke(true.B)
          } else {
            dut.io.in.valid.poke(false.B)
          }

          dut.io.out.ready.poke(random.nextBoolean().B)
          val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
          val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
          if (outFire) observed += dut.io.out.bits.samples(0).peek().litValue

          dut.clock.step()
          if (inFire) {
            sendIndex += 1
            holding = false
          }
          cycles += 1
        }

        assert(cycles < 20000, s"frame $frameIndex did not drain")
        assert(observed.toSeq == samples.map(signedBits(_, 32)), s"frame $frameIndex mismatch")

        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        waitCycles = 0
        while ((!dut.io.compressorResult.valid.peek().litToBoolean ||
                !dut.io.decompressorResult.valid.peek().litToBoolean) && waitCycles < 100) {
          dut.clock.step()
          waitCycles += 1
        }
        assert(waitCycles < 100, s"frame $frameIndex did not report completion")
        dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
        dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
        dut.io.compressorResult.bits.frameId.expect(frameId.U)
        dut.io.decompressorResult.bits.frameId.expect(frameId.U)

        dut.io.compressorResult.ready.poke(true.B)
        dut.io.decompressorResult.ready.poke(true.B)
        dut.clock.step()
        dut.io.compressorResult.ready.poke(false.B)
        dut.io.decompressorResult.ready.poke(false.B)
      }
    }
  }
}
