/*
 * ReMoZ | sperr | SperrBinary64OutlierQuantizer256Spec
 *
 * - Identify and quantize the exact official PWE correction field.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

class SperrBinary64OutlierQuantizer256Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val evidence = Paths.get(
    "../evaluation/results/sperr_fp32_2d_reference_20260906")

  private def readBits(name: String): Vector[BigInt] = {
    val bytes = Files.readAllBytes(evidence.resolve(name))
    val buffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(256)(BigInt(buffer.getLong()) & ((BigInt(1) << 64) - 1))
  }

  private def waitUntil(limit: Int = 2000)(predicate: => Boolean)(
      dut: SperrBinary64OutlierQuantizer256): Unit = {
    var cycles = 0
    while (!predicate && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(predicate, s"outlier quantizer timed out after $cycles cycles")
  }

  behavior of "SperrBinary64OutlierQuantizer256"

  it should "identify and quantize the exact official PWE correction field" in {
    test(new SperrBinary64OutlierQuantizer256)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.cfg.bits.pweBits.poke(
        BigInt(java.lang.Double.doubleToRawLongBits(0.01)) .U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val original = readBits("official_16x16_conditioned.f64")
      val reconstructed = readBits(
        "official_16x16_pwe_0p01_preoutlier_conditioned.f64")
      val magnitudes = ArrayBuffer.empty[BigInt]
      val signs = ArrayBuffer.empty[Boolean]

      original.indices.foreach { index =>
        waitUntil()(dut.io.in.ready.peek().litToBoolean)(dut)
        dut.io.in.bits.originalBits.poke(original(index).U)
        dut.io.in.bits.reconstructedBits.poke(reconstructed(index).U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        waitUntil()(dut.io.out.valid.peek().litToBoolean)(dut)
        magnitudes += dut.io.out.bits.magnitude.peek().litValue
        signs += dut.io.out.bits.nonnegative.peek().litToBoolean
        dut.clock.step()
      }

      assert(magnitudes.toVector == Vector.tabulate(256)(i =>
        if (i == 15) BigInt(1) else BigInt(0)))
      assert(signs.toVector == Vector.tabulate(256)(i => i != 15))
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
