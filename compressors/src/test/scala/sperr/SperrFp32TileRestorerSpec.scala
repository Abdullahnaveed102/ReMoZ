/*
 * ReMoZ | sperr | SperrFp32TileRestorerSpec
 *
 * - Restore the official corrected conditioned tile to official FP32 output.
 * - Expand an exact constant and reject malformed configuration.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

class SperrFp32TileRestorerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SperrFp32TileRestorer"

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val evidence = root.resolve(
    "evaluation/results/sperr_fp32_2d_reference_20260906")

  private def u64(path: java.nio.file.Path): Vector[BigInt] = {
    val b = ByteBuffer.wrap(Files.readAllBytes(path)).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(b.remaining() / 8)(BigInt(b.getLong()) & ((BigInt(1) << 64) - 1))
  }

  private def u32(path: java.nio.file.Path): Vector[BigInt] = {
    val b = ByteBuffer.wrap(Files.readAllBytes(path)).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(b.remaining() / 4)(BigInt(b.getInt()) & 0xffffffffL)
  }

  private def bits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) & ((BigInt(1) << 64) - 1)

  it should "restore the official corrected conditioned tile to official FP32 output" in {
    test(new SperrFp32TileRestorer) { dut =>
      dut.clock.setTimeout(0)
      val pre = u64(evidence.resolve(
        "official_16x16_pwe_0p01_preoutlier_conditioned.f64"))
      val errors = u64(evidence.resolve(
        "official_16x16_pwe_0p01_outlier_errors.f64"))
        .map(x => java.lang.Double.longBitsToDouble(x.toLong))
      val positions = u64(evidence.resolve(
        "official_16x16_pwe_0p01_outlier_positions.u64")).map(_.toInt)
      val corrected = pre.map(x => java.lang.Double.longBitsToDouble(x.toLong)).toArray
      positions.zip(errors).foreach { case (position, error) =>
        corrected(position) = corrected(position) + error
      }
      val expected = u32(evidence.resolve(
        "official_16x16_pwe_0p01.reconstructed.f32"))
      val header = Files.readAllBytes(evidence.resolve(
        "official_16x16_conditioner_header.bin"))
      val mean = BigInt(ByteBuffer.wrap(header, 1, 8)
        .order(ByteOrder.LITTLE_ENDIAN).getLong()) & ((BigInt(1) << 64) - 1)

      dut.io.summary.bits.isConstant.poke(false.B)
      dut.io.summary.bits.meanOrConstantBits.poke(mean.U)
      dut.io.summary.bits.sampleCount.poke(256.U)
      dut.io.summary.bits.exceptionFlags.poke(0.U)
      dut.io.summary.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      while (!dut.io.summary.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.summary.valid.poke(false.B)

      val observed = ArrayBuffer.empty[BigInt]
      corrected.zipWithIndex.foreach { case (value, index) =>
        dut.io.in.bits.samples(0).poke(bits(value).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) {
          val ready = true
          dut.io.out.ready.poke(ready.B)
          if (dut.io.out.valid.peek().litToBoolean && ready)
            observed += dut.io.out.bits.samples(0).peek().litValue
          dut.clock.step()
        }
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        var received = false
        while (!received) {
          val ready = true
          dut.io.out.ready.poke(ready.B)
          if (dut.io.out.valid.peek().litToBoolean && ready) {
            dut.io.out.bits.frameStart.expect((index == 0).B)
            dut.io.out.bits.frameEnd.expect((index == 255).B)
            observed += dut.io.out.bits.samples(0).peek().litValue
            received = true
          }
          dut.clock.step()
        }
      }
      assert(observed.toVector == expected)
    }
  }

  it should "expand an exact constant and reject malformed configuration" in {
    test(new SperrFp32TileRestorer) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.summary.bits.isConstant.poke(true.B)
      dut.io.summary.bits.meanOrConstantBits.poke(bits(-3.25).U)
      dut.io.summary.bits.sampleCount.poke(256.U)
      dut.io.summary.bits.exceptionFlags.poke(0.U)
      dut.io.summary.valid.poke(true.B)
      dut.clock.step()
      dut.io.summary.valid.poke(false.B)
      var count = 0
      while (count < 256) {
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.samples(0).expect("hc0500000".U)
          dut.io.out.bits.frameStart.expect((count == 0).B)
          dut.io.out.bits.frameEnd.expect((count == 255).B)
          count += 1
        }
        dut.clock.step()
      }

      dut.io.summary.bits.sampleCount.poke(255.U)
      dut.io.summary.valid.poke(true.B)
      dut.io.summary.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
    }
  }
}
