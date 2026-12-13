/*
 * ReMoZ | peh | PredictiveEscapeMapperIterativeSpec
 *
 * - Match the independent oracle for unsigned and signed streams.
 * - Retain exact semantics at every 32-bit domain boundary.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.PredictiveEscapeGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Equivalence, boundary, stall, rejection, and recovery checks. */
class PredictiveEscapeMapperIterativeSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeMapperIterative"

  private def runCase(
      bits: Int,
      signed: Boolean,
      samples: Seq[BigInt],
      errorBound: BigInt,
      restartInterval: Int,
      seed: Int,
      quotientBitsPerCycle: Int = 2
  ): Unit = {
    val expected = PredictiveEscapeGolden.encode(
      samples, bits, signed, errorBound, restartInterval)

    test(new PredictiveEscapeMapperIterative(
      bits, signed, maxFrameSamples = 256,
      quotientBitsPerCycle = quotientBitsPerCycle)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(0x49.U)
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
      var holdingInput = false
      var cycles = 0
      while (received < samples.size && cycles < 30000) {
        if (!holdingInput && sent < samples.size && random.nextInt(3) != 0)
          holdingInput = true
        dut.io.in.valid.poke(holdingInput.B)
        if (holdingInput) {
          dut.io.in.bits.samples(0).poke(
            PredictiveEscapeGolden.bitPattern(samples(sent), bits).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == samples.size - 1).B)
        }
        dut.io.out.ready.poke((random.nextInt(4) != 0).B)

        val inputFire = dut.io.in.valid.peekBoolean() &&
          dut.io.in.ready.peekBoolean()
        val outputFire = dut.io.out.valid.peekBoolean() &&
          dut.io.out.ready.peekBoolean()

        // Checking every valid cycle also proves that the registered atom is
        // stable while ready is deasserted.
        if (dut.io.out.valid.peekBoolean()) {
          val atom = expected(received)
          dut.io.out.bits.denseData.expect(atom.code.U)
          dut.io.out.bits.needsSide.expect(atom.side.nonEmpty.B)
          dut.io.out.bits.sideData.expect(atom.side.map(value =>
            PredictiveEscapeGolden.bitPattern(value, bits)
          ).getOrElse(BigInt(0)).U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == samples.size - 1).B)
        }
        dut.io.error.valid.expect(false.B)

        dut.clock.step()
        if (inputFire) {
          sent += 1
          holdingInput = false
        }
        if (outputFire) received += 1
        cycles += 1
      }

      assert(cycles < 30000)
      assert(sent == samples.size)
      assert(received == samples.size)
      dut.io.busy.expect(false.B)
    }
  }

  it should "match the independent oracle for unsigned and signed streams" in {
    runCase(
      bits = 8,
      signed = false,
      samples = Seq(100, 101, 103, 250, 249, 250, 0, 255, 254).map(BigInt(_)),
      errorBound = 1,
      restartInterval = 4,
      seed = 0x49504531
    )
    runCase(
      bits = 8,
      signed = true,
      samples = Seq(-100, -99, -97, 100, 99, -128, -127, 127).map(BigInt(_)),
      errorBound = 1,
      restartInterval = 4,
      seed = 0x49504532
    )
  }

  it should "retain exact semantics at every 32-bit domain boundary" in {
    runCase(
      bits = 32,
      signed = false,
      samples = Seq(
        BigInt(0), BigInt(1), BigInt("2147483648"),
        BigInt("4294967295"), BigInt("4294967294"), BigInt(17)
      ),
      errorBound = BigInt("4294967295"),
      restartInterval = 3,
      seed = 0x49504533
    )
    runCase(
      bits = 32,
      signed = true,
      samples = Seq(
        BigInt(Int.MinValue), BigInt(Int.MinValue) + 1,
        BigInt(-7), BigInt(Int.MaxValue), BigInt(Int.MaxValue) - 1,
        BigInt(9)
      ),
      errorBound = BigInt(Int.MaxValue),
      restartInterval = 3,
      seed = 0x49504534
    )
  }

  it should "match the oracle with the three-bit UInt16 divider schedule" in {
    val random = new Random(0x49504535)
    val samples = Seq(
      BigInt(0), BigInt(1), BigInt(32767), BigInt(32768),
      BigInt(65534), BigInt(65535), BigInt(17), BigInt(65000)
    ) ++ Seq.fill(56)(BigInt(16, random))
    runCase(
      bits = 16,
      signed = false,
      samples = samples,
      errorBound = 1,
      restartInterval = 7,
      seed = 0x49504536,
      quotientBitsPerCycle = 3
    )
  }

  it should "reject bad contracts and recover after a malformed stream" in {
    test(new PredictiveEscapeMapperIterative(
      8, signedData = false, maxFrameSamples = 16)) { dut =>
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
      dut.io.config.valid.poke(false.B)

      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(2.U)
      dut.io.config.bits.sampleCount.poke(2.U)
      dut.io.config.bits.errorBound.poke(1.U)
      dut.io.config.bits.restartInterval.poke(2.U)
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
      dut.io.in.valid.poke(false.B)
      dut.io.busy.expect(false.B)

      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(3.U)
      dut.io.config.bits.sampleCount.poke(1.U)
      dut.io.config.bits.errorBound.poke(1.U)
      dut.io.config.bits.restartInterval.poke(1.U)
      dut.io.config.ready.expect(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke(201.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.denseData.expect(0.U)
      dut.io.out.bits.needsSide.expect(true.B)
      dut.io.out.bits.sideData.expect(201.U)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }
}
