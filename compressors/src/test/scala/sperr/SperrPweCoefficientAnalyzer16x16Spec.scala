/*
 * ReMoZ | sperr | SperrPweCoefficientAnalyzer16x16Spec
 *
 * - Derive official q and width before exactly replaying the tile.
 * - Reject invalid PWE and malformed tiles with typed errors.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}

class SperrPweCoefficientAnalyzer16x16Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val evidence = Paths.get(
    "../evaluation/results/sperr_fp32_2d_reference_20260906")
  private val mask64 = (BigInt(1) << 64) - 1
  private def unsigned(value: Long): BigInt = BigInt(value) & mask64
  private def bits(value: Double): BigInt = unsigned(
    java.lang.Double.doubleToRawLongBits(value))
  private def readLongs(name: String): Vector[BigInt] = {
    val bytes = Files.readAllBytes(evidence.resolve(name))
    val buffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(bytes.length / 8)(unsigned(buffer.getLong()))
  }

  behavior of "SperrPweCoefficientAnalyzer16x16"

  it should "derive official q and width before exactly replaying the tile" in {
    val coefficients = readLongs("official_16x16_cdf97.f64")
    val q = readLongs("official_16x16_pwe_0p01_q.f64").head
    test(new SperrPweCoefficientAnalyzer16x16) { dut =>
      dut.io.pwe.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.metadata.ready.poke(false.B)
      dut.io.replay.ready.poke(false.B)
      dut.clock.step()

      dut.io.pwe.bits.poke(bits(0.01).U)
      dut.io.pwe.valid.poke(true.B)
      dut.io.pwe.ready.expect(true.B)
      dut.clock.step()
      dut.io.pwe.valid.poke(false.B)
      coefficients.indices.foreach { index =>
        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.samples(0).poke(coefficients(index).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)

      var wait = 0
      while (!dut.io.metadata.valid.peek().litToBoolean && wait < 500) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        wait += 1
      }
      assert(wait < 500, "SPERR PWE metadata timed out")
      dut.io.metadata.bits.qBits.expect(q.U)
      dut.io.metadata.bits.integerWidthBytes.expect(2.U)
      dut.io.metadata.bits.sampleCount.expect(256.U)
      dut.clock.step(3)
      dut.io.metadata.valid.expect(true.B)
      dut.io.metadata.bits.qBits.expect(q.U)
      dut.io.metadata.ready.poke(true.B)
      dut.clock.step()
      dut.io.metadata.ready.poke(false.B)

      coefficients.indices.foreach { index =>
        wait = 0
        while (!dut.io.replay.valid.peek().litToBoolean && wait < 20) {
          dut.clock.step()
          wait += 1
        }
        assert(wait < 20, s"replay $index timed out")
        dut.io.replay.bits.samples(0).expect(coefficients(index).U)
        dut.io.replay.bits.nSamples.expect(1.U)
        dut.io.replay.bits.frameStart.expect((index == 0).B)
        dut.io.replay.bits.frameEnd.expect((index == 255).B)
        if (index % 13 == 0) {
          dut.clock.step(2)
          dut.io.replay.valid.expect(true.B)
          dut.io.replay.bits.samples(0).expect(coefficients(index).U)
        }
        dut.io.replay.ready.poke(true.B)
        dut.clock.step()
        dut.io.replay.ready.poke(false.B)
      }
      dut.io.pwe.ready.expect(true.B)
    }
  }

  it should "reject invalid PWE and malformed tiles with typed errors" in {
    test(new SperrPweCoefficientAnalyzer16x16) { dut =>
      dut.io.pwe.valid.poke(true.B)
      dut.io.pwe.bits.poke(0.U)
      dut.io.in.valid.poke(false.B)
      dut.io.metadata.ready.poke(true.B)
      dut.io.replay.ready.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(modularhwcomp.protocol.StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.pwe.valid.poke(false.B)
      dut.clock.step()

      dut.io.pwe.valid.poke(true.B)
      dut.io.pwe.bits.poke(bits(0.01).U)
      dut.clock.step()
      dut.io.pwe.valid.poke(false.B)
      dut.io.in.bits.samples(0).poke(bits(1.0).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(modularhwcomp.protocol.StreamStatus.ProtocolViolation)
      dut.clock.step()
    }
  }
}
