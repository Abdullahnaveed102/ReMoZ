/*
 * ReMoZ | sperr | SperrSpeck2dUInt16Encoder16x16Spec
 *
 * - Emit the exact official 378-byte SPECK2D substream.
 * - Emit the canonical zero-plane header for an all-zero tile.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

class SperrSpeck2dUInt16Encoder16x16Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val evidence = Paths.get(
    "../evaluation/results/sperr_fp32_2d_reference_20260906")
  private def readMagnitudes(): Vector[BigInt] = {
    val data = Files.readAllBytes(
      evidence.resolve("official_16x16_pwe_0p01_magnitudes.u64"))
    val buffer = ByteBuffer.wrap(data).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(256)(BigInt(buffer.getLong()) & ((BigInt(1) << 64) - 1))
  }
  private val signs = Files.readAllBytes(
    evidence.resolve("official_16x16_pwe_0p01_signs.u8")).toVector.map(_ != 0)
  private val expected = Files.readAllBytes(
    evidence.resolve("official_16x16_pwe_0p01_speck2d.bin")).toVector

  private def driveTile(
      dut: SperrSpeck2dUInt16Encoder16x16,
      magnitudes: Vector[BigInt],
      signValues: Vector[Boolean]): Unit = {
    magnitudes.indices.foreach { index =>
      dut.io.in.ready.expect(true.B)
      dut.io.in.bits.magnitude.poke(magnitudes(index).U)
      dut.io.in.bits.nonnegative.poke(signValues(index).B)
      dut.io.in.bits.exceptionFlags.poke(0.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == 255).B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
    }
    dut.io.in.valid.poke(false.B)
  }

  private def collect(
      dut: SperrSpeck2dUInt16Encoder16x16,
      limit: Int = 200000): Vector[Byte] = {
    val result = ArrayBuffer.empty[Byte]
    var cycles = 0
    var complete = false
    dut.io.out.ready.poke(true.B)
    while (!complete && cycles < limit) {
      if (dut.io.out.valid.peek().litToBoolean) {
        if (result.isEmpty) dut.io.out.bits.frameStart.expect(true.B)
        else dut.io.out.bits.frameStart.expect(false.B)
        result += dut.io.out.bits.data.peek().litValue.toByte
        complete = dut.io.out.bits.frameEnd.peek().litToBoolean
      }
      dut.clock.step()
      cycles += 1
    }
    assert(complete, s"SPECK2D encoding timed out after $cycles cycles")
    result.toVector
  }

  behavior of "SperrSpeck2dUInt16Encoder16x16"

  it should "emit the exact official 378-byte SPECK2D substream" in {
    test(new SperrSpeck2dUInt16Encoder16x16)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      driveTile(dut, readMagnitudes(), signs)
      val actual = collect(dut)
      assert(actual == expected,
        s"first mismatch=${actual.zip(expected).indexWhere { case (a, b) => a != b }} " +
          s"actual=${actual.size} expected=${expected.size}")
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "emit the canonical zero-plane header for an all-zero tile" in {
    test(new SperrSpeck2dUInt16Encoder16x16)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      driveTile(dut, Vector.fill(256)(BigInt(0)), Vector.fill(256)(true))
      assert(collect(dut) == Vector.fill(9)(0.toByte))
    }
  }
}
