/*
 * ReMoZ | sperr | SperrBinary64OutlierCorrector256Spec
 *
 * - Apply the official decoded one-position correction exactly.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

class SperrBinary64OutlierCorrector256Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val evidence = Paths.get(
    "../evaluation/results/sperr_fp32_2d_reference_20260906")
  private val raw = Files.readAllBytes(evidence.resolve(
    "official_16x16_pwe_0p01_preoutlier_conditioned.f64"))
  private val inputBits = {
    val buffer = ByteBuffer.wrap(raw).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(256)(buffer.getLong())
  }

  private def waitUntil(limit: Int = 2000)(predicate: => Boolean)(
      dut: SperrBinary64OutlierCorrector256): Unit = {
    var cycles = 0
    while (!predicate && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(predicate, s"outlier corrector timed out after $cycles cycles")
  }

  behavior of "SperrBinary64OutlierCorrector256"

  it should "apply the official decoded one-position correction exactly" in {
    test(new SperrBinary64OutlierCorrector256)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.bits.pweBits.poke(
        BigInt(java.lang.Double.doubleToRawLongBits(0.01)).U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val actual = ArrayBuffer.empty[Long]
      inputBits.indices.foreach { index =>
        waitUntil()(dut.io.in.ready.peek().litToBoolean)(dut)
        dut.io.in.bits.reconstructedBits.poke(
          (BigInt(inputBits(index)) & ((BigInt(1) << 64) - 1)).U)
        dut.io.in.bits.magnitude.poke((if (index == 15) 1 else 0).U)
        dut.io.in.bits.nonnegative.poke((index != 15).B)
        dut.io.in.bits.exceptionFlags.poke(0.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        waitUntil()(dut.io.out.valid.peek().litToBoolean)(dut)
        actual += dut.io.out.bits.samples(0).peek().litValue.toLong
        dut.clock.step()
      }

      val expected = inputBits.updated(15,
        java.lang.Double.doubleToRawLongBits(
          java.lang.Double.longBitsToDouble(inputBits(15)) - 0.011))
      assert(actual.toVector == expected)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
