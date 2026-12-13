/*
 * ReMoZ | sperr | SperrCesmtile11ArithmeticSpec
 *
 * - Match upstream inverse midtread quantization.
 * - Match upstream inverse CDF output.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer

/** Workload regression for the CESM tile that exercises four PWE corrections. */
class SperrCesmtile11ArithmeticSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  private val evidence = Paths.get(
    "../evaluation/results/p6_hardware_parity_sperr_20260923/diagnosis/cesm_tile11")
    .toAbsolutePath.normalize()
  private val mask64 = (BigInt(1) << 64) - 1

  private def words64(path: Path): Vector[BigInt] = {
    val buffer = ByteBuffer.wrap(Files.readAllBytes(path)).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(buffer.remaining() / 8)(BigInt(buffer.getLong()) & mask64)
  }

  behavior of "SPERR CESM tile-11 numerical reconstruction"

  it should "match upstream inverse midtread quantization" in {
    val q = words64(evidence.resolve("q.f64")).head
    val magnitudes = words64(evidence.resolve("magnitudes.u64"))
    val signs = Files.readAllBytes(evidence.resolve("signs.u8")).toVector.map(_ != 0)
    val expected = words64(evidence.resolve("inverse_quantized.f64"))
    test(new SperrBinary64MidtreadDequantizer)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.bits.qBits.poke(q.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      magnitudes.indices.foreach { index =>
        while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
        dut.io.in.bits.magnitude.poke(magnitudes(index).U)
        dut.io.in.bits.nonnegative.poke(signs(index).B)
        dut.io.in.bits.exceptionFlags.poke(0.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        while (!dut.io.out.valid.peekBoolean()) dut.clock.step()
        dut.io.out.bits.samples(0).expect(expected(index).U)
        dut.clock.step()
      }
    }
  }

  it should "match upstream inverse CDF output" in {
    val input = words64(evidence.resolve("inverse_quantized.f64"))
    val expected = words64(evidence.resolve("preoutlier.f64"))
    test(new SperrBinary64Cdf97Transform2D16x16(inverse = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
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
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      val observed = ArrayBuffer.empty[BigInt]
      var cycles = 0
      while (observed.size < 256 && cycles < 300000) {
        if (dut.io.out.valid.peekBoolean())
          observed += dut.io.out.bits.samples(0).peek().litValue
        dut.clock.step()
        cycles += 1
      }
      assert(observed.size == 256)
      val mismatch = observed.zip(expected).indexWhere { case (a, b) => a != b }
      val details = if (mismatch < 0) "none" else
        s"hardware=0x${observed(mismatch).toString(16)} upstream=0x${expected(mismatch).toString(16)}"
      assert(mismatch < 0,
        s"inverse CDF first mismatch index=$mismatch $details")
    }
  }

  it should "identify all four upstream PWE corrections" in {
    val original = words64(evidence.resolve("conditioned.f64"))
    val reconstructed = words64(evidence.resolve("preoutlier.f64"))
    val pwe = BigInt(java.lang.Double.doubleToRawLongBits(0.01)) & mask64
    test(new SperrBinary64OutlierQuantizer256)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.bits.pweBits.poke(pwe.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val magnitudes = ArrayBuffer.empty[BigInt]
      val signs = ArrayBuffer.empty[Boolean]
      original.indices.foreach { index =>
        while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
        dut.io.in.bits.originalBits.poke(original(index).U)
        dut.io.in.bits.reconstructedBits.poke(reconstructed(index).U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        while (!dut.io.out.valid.peekBoolean()) dut.clock.step()
        magnitudes += dut.io.out.bits.magnitude.peek().litValue
        signs += dut.io.out.bits.nonnegative.peekBoolean()
        dut.clock.step()
      }
      val corrections = magnitudes.zip(signs).zipWithIndex.collect {
        case ((magnitude, nonnegative), index) if magnitude != 0 =>
          (index, magnitude, nonnegative)
      }.toVector
      assert(corrections == Vector(
        (149, BigInt(1), false),
        (247, BigInt(1), false),
        (252, BigInt(2), true),
        (255, BigInt(1), false)),
        s"unexpected corrections: $corrections")
    }
  }

  it should "encode the exact four-correction upstream SPECK1D stream" in {
    val expected = Files.readAllBytes(evidence.resolve("upstream_outlier.bin"))
      .toVector.map(_ & 0xff)
    val magnitudes = Vector.tabulate(256) { index =>
      if (index == 252) 2
      else if (index == 149 || index == 247 || index == 255) 1
      else 0
    }
    val signs = Vector.tabulate(256) { index =>
      !(index == 149 || index == 247 || index == 255)
    }
    test(new SperrSpeck1dUInt8Encoder256)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      magnitudes.indices.foreach { index =>
        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.magnitude.poke(magnitudes(index).U)
        dut.io.in.bits.nonnegative.poke(signs(index).B)
        dut.io.in.bits.exceptionFlags.poke(0.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      val observed = ArrayBuffer.empty[Int]
      var complete = false
      var cycles = 0
      while (!complete && cycles < 200000) {
        if (dut.io.out.valid.peekBoolean()) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
          complete = dut.io.out.bits.frameEnd.peekBoolean()
        }
        dut.clock.step()
        cycles += 1
      }
      assert(complete)
      assert(observed.toVector == expected,
        s"SPECK1D mismatch hardware=${observed.toVector} upstream=$expected")
    }
  }
}
