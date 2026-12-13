/*
 * ReMoZ | sperr | SperrBinary64Cdf97Transform2D16x16Spec
 *
 * - Match every official 16x16 forward-transform stored word.
 * - Match every official 16x16 inverse-transform stored word.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact full-tile SPERR row/column scheduling and reciprocal checks. */
class SperrBinary64Cdf97Transform2D16x16Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SperrBinary64Cdf97Transform2D16x16"

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val evidence = root.resolve(
    "evaluation/results/sperr_fp32_2d_reference_20260906")

  private def words(path: Path): Vector[BigInt] = {
    val buffer = ByteBuffer.wrap(Files.readAllBytes(path))
      .order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(buffer.remaining() / 8)(
      BigInt(buffer.getLong()) & ((BigInt(1) << 64) - 1))
  }

  private def exercise(
      dut: SperrBinary64Cdf97Transform2D16x16,
      input: Vector[BigInt],
      expected: Vector[BigInt]): Unit = {
    assert(input.size == 256 && expected.size == 256)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.clock.step()
    input.zipWithIndex.foreach { case (word, index) =>
      dut.io.in.bits.samples(0).poke(word.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == 255).B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
    }
    dut.io.in.valid.poke(false.B)

    val observed = ArrayBuffer.empty[BigInt]
    var cycles = 0
    while (observed.size < 256 && cycles < 300000) {
      val ready = cycles % 11 != 5 && cycles % 11 != 6
      dut.io.out.ready.poke(ready.B)
      if (dut.io.out.valid.peek().litToBoolean && ready) {
        val index = observed.size
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index == 255).B)
        observed += dut.io.out.bits.samples(0).peek().litValue
      }
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 300000, "2-D CDF9/7 transform timed out")
    assert(observed.toVector == expected)
  }

  it should "match every official 16x16 forward-transform stored word" in {
    test(new SperrBinary64Cdf97Transform2D16x16(inverse = false))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      exercise(
        dut,
        words(evidence.resolve("official_16x16_conditioned.f64")),
        words(evidence.resolve("official_16x16_cdf97.f64")))
    }
  }

  it should "match every official 16x16 inverse-transform stored word" in {
    test(new SperrBinary64Cdf97Transform2D16x16(inverse = true))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      exercise(
        dut,
        words(evidence.resolve("official_16x16_cdf97.f64")),
        words(evidence.resolve("official_16x16_cdf97_inverse.f64")))
    }
  }
}
