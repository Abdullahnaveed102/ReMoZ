/*
 * ReMoZ | sperr | SperrBinary64MidtreadQuantizationSpec
 *
 * - Match all 256 official PWE quantized coefficients exactly.
 * - Reject invalid configuration and malformed or non-finite frames.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}

/** Bit-exact tests against intermediates emitted by pinned SPERR v0.8.5. */
class SperrBinary64MidtreadQuantizationSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val evidence = Paths.get(
    "../evaluation/results/sperr_fp32_2d_reference_20260906")
  private val mask64 = (BigInt(1) << 64) - 1

  private def unsigned(value: Long): BigInt = BigInt(value) & mask64

  private def readLongs(name: String): Vector[BigInt] = {
    val bytes = Files.readAllBytes(evidence.resolve(name))
    val buffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(bytes.length / 8)(unsigned(buffer.getLong()))
  }

  private def readSigns(name: String): Vector[Boolean] =
    Files.readAllBytes(evidence.resolve(name)).toVector.map(_ != 0)

  private val qBits = readLongs("official_16x16_pwe_0p01_q.f64").head
  private val transformed = readLongs("official_16x16_cdf97.f64")
  private val expectedMagnitudes =
    readLongs("official_16x16_pwe_0p01_magnitudes.u64")
  private val expectedSigns =
    readSigns("official_16x16_pwe_0p01_signs.u8")
  private val expectedInverse =
    readLongs("official_16x16_pwe_0p01_inverse_quantized.f64")

  behavior of "SperrBinary64MidtreadQuantizer"

  it should "match all 256 official PWE quantized coefficients exactly" in {
    test(new SperrBinary64MidtreadQuantizer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.qBits.poke(qBits.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      for (index <- transformed.indices) {
        var wait = 0
        while (!dut.io.in.ready.peek().litToBoolean && wait < 500) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          wait += 1
        }
        assert(wait < 500, s"quantizer input $index did not become ready")
        dut.io.in.bits.samples(0).poke(transformed(index).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == transformed.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        dut.io.out.ready.poke(false.B)
        wait = 0
        while (!dut.io.out.valid.peek().litToBoolean && wait < 500) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          wait += 1
        }
        assert(wait < 500, s"quantizer output $index timed out")
        dut.io.out.bits.magnitude.expect(expectedMagnitudes(index).U)
        dut.io.out.bits.nonnegative.expect(expectedSigns(index).B)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index == transformed.size - 1).B)
        val retainedMagnitude = dut.io.out.bits.magnitude.peek().litValue
        dut.clock.step(2)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.magnitude.expect(retainedMagnitude.U)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reject invalid configuration and malformed or non-finite frames" in {
    test(new SperrBinary64MidtreadQuantizer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.cfg.bits.qBits.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(modularhwcomp.protocol.StreamStatus.UnsupportedConfig)
      dut.io.cfg.valid.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.qBits.poke(qBits.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.in.bits.samples(0).poke("h7ff0000000000000".U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(modularhwcomp.protocol.StreamStatus.ProtocolViolation)
      dut.clock.step()
    }
  }

  behavior of "SperrBinary64MidtreadDequantizer"

  it should "match every official inverse-quantized coefficient bit exactly" in {
    test(new SperrBinary64MidtreadDequantizer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.bits.qBits.poke(qBits.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      for (index <- expectedMagnitudes.indices) {
        var wait = 0
        while (!dut.io.in.ready.peek().litToBoolean && wait < 500) {
          dut.clock.step()
          wait += 1
        }
        assert(wait < 500, s"dequantizer input $index did not become ready")
        dut.io.in.bits.magnitude.poke(expectedMagnitudes(index).U)
        dut.io.in.bits.nonnegative.poke(expectedSigns(index).B)
        dut.io.in.bits.exceptionFlags.poke(0.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == expectedMagnitudes.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        wait = 0
        while (!dut.io.out.valid.peek().litToBoolean && wait < 500) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          wait += 1
        }
        assert(wait < 500, s"dequantizer output $index timed out")
        dut.io.out.bits.samples(0).expect(expectedInverse(index).U)
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index == expectedMagnitudes.size - 1).B)
        dut.clock.step()
      }
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
