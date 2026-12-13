/*
 * ReMoZ | peh | PredictiveEscapeReconstructorPipelinedSpec
 *
 * - Preserve unsigned and signed boundary arithmetic under stalls.
 * - Suppress an overflowing sample and recover without reset.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.PredictiveEscapeGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Locks registered PEH1 recurrence, stalls, exact widths, and recovery. */
class PredictiveEscapeReconstructorPipelinedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeReconstructorPipelined"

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
    test(new PredictiveEscapeReconstructorPipelined(
      bits, signed, maxFrameSamples = 64)) { dut =>
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(12.U)
      dut.io.config.bits.sampleCount.poke(samples.size.U)
      dut.io.config.bits.errorBound.poke(errorBound.U)
      dut.io.config.bits.restartInterval.poke(restartInterval.U)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.config.ready.expect(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      val random = new Random(seed)
      var sent = 0
      var received = 0
      var holding = false
      var cycles = 0
      while (received < atoms.size && cycles < 6000) {
        if (!holding && sent < atoms.size && random.nextInt(3) != 0)
          holding = true
        if (holding) {
          val atom = atoms(sent)
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.denseData.poke(atom.code.U)
          dut.io.in.bits.needsSide.poke(atom.side.nonEmpty.B)
          dut.io.in.bits.sideData.poke(
            atom.side.map(value =>
              PredictiveEscapeGolden.bitPattern(value, bits)
            ).getOrElse(BigInt(0)).U
          )
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == atoms.size - 1).B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke((random.nextInt(4) != 0).B)

        val inputFire =
          dut.io.in.valid.peekBoolean() && dut.io.in.ready.peekBoolean()
        val outputFire =
          dut.io.out.valid.peekBoolean() && dut.io.out.ready.peekBoolean()
        assert(!(inputFire && outputFire),
          "dependent PEH1 samples must not overlap the commit boundary")

        if (dut.io.out.valid.peekBoolean()) {
          val atom = atoms(received)
          dut.io.out.bits.samples(0).expect(
            PredictiveEscapeGolden.bitPattern(
              atom.reconstructed, bits).U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == atoms.size - 1).B)
        }
        dut.io.error.valid.expect(false.B)

        dut.clock.step()
        if (inputFire) {
          sent += 1
          holding = false
        }
        if (outputFire) received += 1
        cycles += 1
      }

      assert(cycles < 6000)
      assert(sent == atoms.size)
      assert(received == atoms.size)
      dut.io.busy.expect(false.B)
      samples.zip(atoms).foreach { case (original, atom) =>
        assert((original - atom.reconstructed).abs <= errorBound)
        if (atom.side.nonEmpty) assert(original == atom.reconstructed)
      }
    }
  }

  it should "preserve unsigned and signed boundary arithmetic under stalls" in {
    runCase(
      bits = 16,
      signed = false,
      samples = Seq(
        BigInt(0), BigInt(1), BigInt(100), BigInt(103),
        BigInt(65535), BigInt(65534), BigInt(17), BigInt(19)
      ),
      errorBound = 3,
      restartInterval = 4,
      seed = 0x70656831
    )
    runCase(
      bits = 32,
      signed = true,
      samples = Seq(
        BigInt(Int.MinValue), BigInt(Int.MinValue) + 1,
        BigInt(-9), BigInt(-6), BigInt(Int.MaxValue),
        BigInt(Int.MaxValue) - 1, BigInt(11)
      ),
      errorBound = 3,
      restartInterval = 3,
      seed = 0x70656832
    )
  }

  it should "suppress an overflowing sample and recover without reset" in {
    test(new PredictiveEscapeReconstructorPipelined(
      8, signedData = false, maxFrameSamples = 16)) { dut =>
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(1.U)
      dut.io.config.bits.sampleCount.poke(2.U)
      dut.io.config.bits.errorBound.poke(1.U)
      dut.io.config.bits.restartInterval.poke(2.U)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      // Exact anchor at zero.
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.denseData.poke(0.U)
      dut.io.in.bits.needsSide.poke(true.B)
      dut.io.in.bits.sideData.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(0.U)
      dut.clock.step()

      // Code one represents a negative residual and falls below UInt8 zero.
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.denseData.poke(1.U)
      dut.io.in.bits.needsSide.poke(false.B)
      dut.io.in.bits.sideData.poke(0.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 12) {
        dut.io.out.valid.expect(false.B)
        if (dut.io.error.valid.peekBoolean()) {
          dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
          sawError = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)
      dut.io.busy.expect(false.B)

      while (!dut.io.config.ready.peekBoolean()) dut.clock.step()
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(2.U)
      dut.io.config.bits.sampleCount.poke(1.U)
      dut.io.config.bits.errorBound.poke(1.U)
      dut.io.config.bits.restartInterval.poke(1.U)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.denseData.poke(0.U)
      dut.io.in.bits.needsSide.poke(true.B)
      dut.io.in.bits.sideData.poke(200.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(200.U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }
}
