/*
 * ReMoZ | sperr | SperrSpeck1dUInt8Encoder256Spec
 *
 * - Emit the exact official outlier correction substream.
 * - Emit the canonical zero-plane header.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

class SperrSpeck1dUInt8Encoder256Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val expected = Files.readAllBytes(Paths.get(
    "../evaluation/results/sperr_fp32_2d_reference_20260906/" +
      "official_16x16_pwe_0p01_outlier_speck1d.bin")).toVector

  private def drive(
      dut: SperrSpeck1dUInt8Encoder256,
      magnitudes: Vector[Int],
      signs: Vector[Boolean]): Unit = {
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
  }

  private def collect(
      dut: SperrSpeck1dUInt8Encoder256,
      limit: Int = 100000): Vector[Byte] = {
    val bytes = ArrayBuffer.empty[Byte]
    dut.io.out.ready.poke(true.B)
    var cycles = 0
    var complete = false
    while (!complete && cycles < limit) {
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.frameStart.expect(bytes.isEmpty.B)
        bytes += dut.io.out.bits.data.peek().litValue.toByte
        complete = dut.io.out.bits.frameEnd.peek().litToBoolean
      }
      dut.clock.step()
      cycles += 1
    }
    assert(complete, s"SPECK1D encoding timed out after $cycles cycles")
    bytes.toVector
  }

  behavior of "SperrSpeck1dUInt8Encoder256"

  it should "emit the exact official outlier correction substream" in {
    test(new SperrSpeck1dUInt8Encoder256)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      val magnitudes = Vector.tabulate(256)(index => if (index == 15) 1 else 0)
      val signs = Vector.tabulate(256)(index => index != 15)
      drive(dut, magnitudes, signs)
      assert(collect(dut) == expected)
    }
  }

  it should "emit the canonical zero-plane header" in {
    test(new SperrSpeck1dUInt8Encoder256)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      drive(dut, Vector.fill(256)(0), Vector.fill(256)(true))
      assert(collect(dut) == Vector.fill(9)(0.toByte))
    }
  }
}
