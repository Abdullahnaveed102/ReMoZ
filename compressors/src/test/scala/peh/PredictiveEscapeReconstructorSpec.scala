/*
 * ReMoZ | peh | PredictiveEscapeReconstructorSpec
 *
 * - Reconstruct unsigned and signed streams with bounded error.
 * - Reconstruct the 32-bit signed and unsigned boundary cases.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.PredictiveEscapeGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Checks PEH1 inverse recurrence, exact escapes, and malformed rejection. */
class PredictiveEscapeReconstructorSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeReconstructor"

  private def runCase(
      bits: Int,
      signed: Boolean,
      samples: Seq[BigInt],
      errorBound: BigInt,
      restartInterval: Int,
      seed: Int
  ): Unit = {
    val atoms = PredictiveEscapeGolden.encode(
      samples, bits, signed, errorBound, restartInterval)
    test(new PredictiveEscapeReconstructor(
      bits, signed, maxFrameSamples = 64)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(9.U)
      dut.io.config.bits.sampleCount.poke(samples.size.U)
      dut.io.config.bits.errorBound.poke(errorBound.U)
      dut.io.config.bits.restartInterval.poke(restartInterval.U)
      dut.io.config.ready.expect(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      val random = new Random(seed)
      var sent = 0
      var received = 0
      var holding = false
      var cycles = 0
      while (received < samples.size && cycles < 3000) {
        if (!holding && sent < atoms.size && random.nextBoolean()) holding = true
        if (holding) {
          val atom = atoms(sent)
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.denseData.poke(atom.code.U)
          dut.io.in.bits.needsSide.poke(atom.side.nonEmpty.B)
          dut.io.in.bits.sideData.poke(atom.side.map(value =>
            PredictiveEscapeGolden.bitPattern(value, bits)).getOrElse(BigInt(0)).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == atoms.size - 1).B)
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
          dut.io.out.bits.samples(0).expect(
            PredictiveEscapeGolden.bitPattern(
              atoms(received).reconstructed, bits).U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == atoms.size - 1).B)
        }
        dut.io.error.valid.expect(false.B)

        dut.clock.step()
        if (inFire) { sent += 1; received += 1; holding = false }
        cycles += 1
      }

      assert(cycles < 3000)
      assert(sent == atoms.size)
      assert(received == atoms.size)
      dut.io.busy.expect(false.B)
      samples.zip(atoms).foreach { case (original, atom) =>
        assert((original - atom.reconstructed).abs <= errorBound)
        if (atom.side.nonEmpty) assert(original == atom.reconstructed)
      }
    }
  }

  it should "reconstruct unsigned and signed streams with bounded error" in {
    runCase(
      bits = 8,
      signed = false,
      Seq(100, 101, 103, 250, 249, 250, 0, 255, 254).map(BigInt(_)),
      errorBound = 1,
      restartInterval = 4,
      seed = 0x50454931
    )
    runCase(
      bits = 8,
      signed = true,
      Seq(-100, -99, -97, 100, 99, -128, -127, 127).map(BigInt(_)),
      errorBound = 1,
      restartInterval = 4,
      seed = 0x50454932
    )
  }

  it should "reconstruct the 32-bit signed and unsigned boundary cases" in {
    runCase(
      bits = 32,
      signed = false,
      Seq(
        BigInt(0), BigInt(1), BigInt("2147483648"),
        BigInt("4294967295"), BigInt("4294967294"), BigInt(17)
      ),
      errorBound = 3,
      restartInterval = 3,
      seed = 0x50454933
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
      seed = 0x50454934
    )
  }

  it should "reject a non-escape restart anchor" in {
    test(new PredictiveEscapeReconstructor(8, signedData = false, 16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(1.U)
      dut.io.config.bits.sampleCount.poke(1.U)
      dut.io.config.bits.errorBound.poke(1.U)
      dut.io.config.bits.restartInterval.poke(1.U)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.denseData.poke(64.U)
      dut.io.in.bits.needsSide.poke(false.B)
      dut.io.in.bits.sideData.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject reconstruction outside the unsigned domain" in {
    test(new PredictiveEscapeReconstructor(8, signedData = false, 16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(1.U)
      dut.io.config.bits.sampleCount.poke(2.U)
      dut.io.config.bits.errorBound.poke(1.U)
      dut.io.config.bits.restartInterval.poke(2.U)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.denseData.poke(0.U)
      dut.io.in.bits.needsSide.poke(true.B)
      dut.io.in.bits.sideData.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.clock.step()

      dut.io.in.bits.denseData.poke(1.U)
      dut.io.in.bits.needsSide.poke(false.B)
      dut.io.in.bits.sideData.poke(0.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject a frame count above its elaborated capacity" in {
    test(new PredictiveEscapeReconstructor(8, signedData = false, 16)) { dut =>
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
