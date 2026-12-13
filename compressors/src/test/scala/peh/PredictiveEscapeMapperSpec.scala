/*
 * ReMoZ | peh | PredictiveEscapeMapperSpec
 *
 * - Map unsigned data with predictable codes, forced anchors, and escapes.
 * - Preserve signed extrema while using the same centered code map.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.PredictiveEscapeGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Checks reconstructed-feedback mapping, restarts, escapes, and stalls. */
class PredictiveEscapeMapperSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeMapper"

  private def runCase(
      bits: Int,
      signed: Boolean,
      samples: Seq[BigInt],
      errorBound: BigInt,
      restartInterval: Int,
      seed: Int
  ): Unit = {
    val expected = PredictiveEscapeGolden.encode(
      samples, bits, signed, errorBound, restartInterval)
    test(new PredictiveEscapeMapper(bits, signed, maxFrameSamples = 64)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(9.U)
      dut.io.config.bits.sampleCount.poke(samples.size.U)
      dut.io.config.bits.errorBound.poke(errorBound.U)
      dut.io.config.bits.restartInterval.poke(restartInterval.U)
      dut.io.config.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      val random = new Random(seed)
      var sent = 0
      var received = 0
      var holding = false
      var cycles = 0
      while (received < samples.size && cycles < 3000) {
        if (!holding && sent < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.samples(0).poke(
            PredictiveEscapeGolden.bitPattern(samples(sent), bits).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == samples.size - 1).B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        assert(inFire == outFire)

        if (dut.io.out.valid.peek().litToBoolean) {
          val atom = expected(received)
          dut.io.out.bits.denseData.expect(atom.code.U)
          dut.io.out.bits.needsSide.expect(atom.side.nonEmpty.B)
          dut.io.out.bits.sideData.expect(atom.side.map(value =>
            PredictiveEscapeGolden.bitPattern(value, bits)).getOrElse(BigInt(0)).U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == samples.size - 1).B)
        }
        dut.io.error.valid.expect(false.B)

        dut.clock.step()
        if (inFire) { sent += 1; received += 1; holding = false }
        cycles += 1
      }

      assert(cycles < 3000)
      assert(sent == samples.size)
      assert(received == samples.size)
      dut.io.busy.expect(false.B)
    }
  }

  it should "map unsigned data with predictable codes, forced anchors, and escapes" in {
    runCase(
      bits = 8,
      signed = false,
      Seq(100, 101, 103, 250, 249, 250, 0, 255, 254).map(BigInt(_)),
      errorBound = 1,
      restartInterval = 4,
      seed = 0x50454831
    )
  }

  it should "preserve signed extrema while using the same centered code map" in {
    runCase(
      bits = 8,
      signed = true,
      Seq(-100, -99, -97, 100, 99, -128, -127, 127).map(BigInt(_)),
      errorBound = 1,
      restartInterval = 4,
      seed = 0x50454832
    )
  }

  it should "cover the parameterized 32-bit unsigned and signed domains" in {
    runCase(
      bits = 32,
      signed = false,
      Seq(
        BigInt(0), BigInt(1), BigInt("2147483648"),
        BigInt("4294967295"), BigInt("4294967294"), BigInt(17)
      ),
      errorBound = 3,
      restartInterval = 3,
      seed = 0x50454833
    )
    runCase(
      bits = 32,
      signed = true,
      Seq(
        BigInt(Int.MinValue), BigInt(Int.MinValue) + 1,
        BigInt(-7), BigInt(Int.MaxValue), BigInt(Int.MaxValue) - 1,
        BigInt(9)
      ),
      errorBound = 3,
      restartInterval = 3,
      seed = 0x50454834
    )
  }

  it should "reject invalid bounds and malformed frame markers" in {
    test(new PredictiveEscapeMapper(8, signedData = false, 16)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(1.U)
      dut.io.config.bits.sampleCount.poke(2.U)
      dut.io.config.bits.errorBound.poke(0.U)
      dut.io.config.bits.restartInterval.poke(2.U)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()

      dut.io.config.bits.errorBound.poke(1.U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke(7.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject a frame count above its elaborated capacity" in {
    test(new PredictiveEscapeMapper(8, signedData = false, 16)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(1.U)
      dut.io.config.bits.sampleCount.poke(17.U)
      dut.io.config.bits.errorBound.poke(1.U)
      dut.io.config.bits.restartInterval.poke(1.U)
      dut.io.config.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }
}
