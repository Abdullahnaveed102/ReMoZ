/*
 * ReMoZ | sperr | SperrSpeck1dUInt8Decoder256Spec
 *
 * - Decode the official one-correction PWE suffix.
 * - Decode the canonical zero-plane stream.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

class SperrSpeck1dUInt8Decoder256Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val encoded = Files.readAllBytes(Paths.get(
    "../evaluation/results/sperr_fp32_2d_reference_20260906/" +
      "official_16x16_pwe_0p01_outlier_speck1d.bin")).toVector

  private def drive(
      dut: SperrSpeck1dUInt8Decoder256,
      stream: Vector[Byte]): Unit = {
    stream.indices.foreach { index =>
      dut.io.in.ready.expect(true.B)
      dut.io.in.bits.data.poke((stream(index) & 0xff).U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == stream.size - 1).B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
    }
    dut.io.in.valid.poke(false.B)
  }

  private def collect(
      dut: SperrSpeck1dUInt8Decoder256,
      limit: Int = 100000): (Vector[BigInt], Vector[Boolean]) = {
    val magnitudes = ArrayBuffer.empty[BigInt]
    val signs = ArrayBuffer.empty[Boolean]
    dut.io.out.ready.poke(true.B)
    var cycles = 0
    while (magnitudes.size < 256 && cycles < limit) {
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.frameStart.expect(magnitudes.isEmpty.B)
        dut.io.out.bits.frameEnd.expect((magnitudes.size == 255).B)
        magnitudes += dut.io.out.bits.magnitude.peek().litValue
        signs += dut.io.out.bits.nonnegative.peek().litToBoolean
      }
      dut.clock.step()
      cycles += 1
    }
    assert(magnitudes.size == 256,
      s"SPECK1D inverse timed out after $cycles cycles")
    (magnitudes.toVector, signs.toVector)
  }

  behavior of "SperrSpeck1dUInt8Decoder256"

  it should "decode the official one-correction PWE suffix" in {
    test(new SperrSpeck1dUInt8Decoder256)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      drive(dut, encoded)
      val (magnitudes, signs) = collect(dut)
      assert(magnitudes == Vector.tabulate(256)(i =>
        if (i == 15) BigInt(1) else BigInt(0)))
      assert(signs == Vector.tabulate(256)(i => i != 15))
    }
  }

  it should "decode the canonical zero-plane stream" in {
    test(new SperrSpeck1dUInt8Decoder256)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      drive(dut, Vector.fill(9)(0.toByte))
      val (magnitudes, signs) = collect(dut)
      assert(magnitudes == Vector.fill(256)(BigInt(0)))
      assert(signs == Vector.fill(256)(true))
    }
  }
}
