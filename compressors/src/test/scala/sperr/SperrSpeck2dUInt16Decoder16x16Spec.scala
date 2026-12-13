/*
 * ReMoZ | sperr | SperrSpeck2dUInt16Decoder16x16Spec
 *
 * - Reproduce the official progressive uint16 reconstruction.
 * - Decode the canonical zero-plane stream.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

class SperrSpeck2dUInt16Decoder16x16Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val evidence = Paths.get(
    "../evaluation/results/sperr_fp32_2d_reference_20260906")
  private val encoded = Files.readAllBytes(
    evidence.resolve("official_16x16_pwe_0p01_speck2d.bin")).toVector

  private def readUnsigned64(name: String): Vector[BigInt] = {
    val data = Files.readAllBytes(evidence.resolve(name))
    val buffer = ByteBuffer.wrap(data).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(256)(BigInt(buffer.getLong()) & ((BigInt(1) << 64) - 1))
  }
  private val expectedMagnitudes = readUnsigned64(
    "official_16x16_pwe_0p01_speck2d_decoded_magnitudes.u64")
  private val expectedSigns = Files.readAllBytes(evidence.resolve(
    "official_16x16_pwe_0p01_speck2d_decoded_signs.u8")).toVector
    .map(_ != 0)

  private def drive(
      dut: SperrSpeck2dUInt16Decoder16x16,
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
      dut: SperrSpeck2dUInt16Decoder16x16,
      limit: Int = 200000): (Vector[BigInt], Vector[Boolean]) = {
    val magnitudes = ArrayBuffer.empty[BigInt]
    val signs = ArrayBuffer.empty[Boolean]
    dut.io.out.ready.poke(true.B)
    var cycles = 0
    while (magnitudes.size < 256 && cycles < limit) {
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.frameStart.expect((magnitudes.isEmpty).B)
        dut.io.out.bits.frameEnd.expect((magnitudes.size == 255).B)
        magnitudes += dut.io.out.bits.magnitude.peek().litValue
        signs += dut.io.out.bits.nonnegative.peek().litToBoolean
      }
      dut.clock.step()
      cycles += 1
    }
    assert(magnitudes.size == 256,
      s"SPECK2D inverse timed out after $cycles cycles")
    (magnitudes.toVector, signs.toVector)
  }

  behavior of "SperrSpeck2dUInt16Decoder16x16"

  it should "reproduce the official progressive uint16 reconstruction" in {
    test(new SperrSpeck2dUInt16Decoder16x16)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      drive(dut, encoded)
      val (magnitudes, signs) = collect(dut)
      assert(magnitudes == expectedMagnitudes)
      assert(signs == expectedSigns)
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "decode the canonical zero-plane stream" in {
    test(new SperrSpeck2dUInt16Decoder16x16)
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
