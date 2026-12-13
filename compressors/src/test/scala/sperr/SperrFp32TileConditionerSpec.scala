/*
 * ReMoZ | sperr | SperrFp32TileConditionerSpec
 *
 * - Match the pinned official 16x16 conditioner exactly under stalls.
 * - Publish only a constant summary and treat signed zeros as equal.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import modularhwcomp.protocol.StreamStatus

import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Golden, constant-field, framing, and backpressure checks for conditioning. */
class SperrFp32TileConditionerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SperrFp32TileConditioner"

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val sourcePath = root.resolve(
    "compressors/00_original/SPERR/test_data/16x16.float")
  private val conditionedPath = root.resolve(
    "evaluation/results/sperr_fp32_2d_reference_20260906/official_16x16_conditioned.f64")
  private val headerPath = root.resolve(
    "evaluation/results/sperr_fp32_2d_reference_20260906/official_16x16_conditioner_header.bin")

  private def uint32Words(path: java.nio.file.Path): Vector[BigInt] = {
    val buffer = ByteBuffer.wrap(Files.readAllBytes(path))
      .order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(buffer.remaining() / 4)(BigInt(buffer.getInt()) & 0xffffffffL)
  }

  private def uint64Words(path: java.nio.file.Path): Vector[BigInt] = {
    val buffer = ByteBuffer.wrap(Files.readAllBytes(path))
      .order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(buffer.remaining() / 8)(
      BigInt(buffer.getLong()) & ((BigInt(1) << 64) - 1))
  }

  private def bits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) &
      ((BigInt(1) << 64) - 1)

  it should "match the pinned official 16x16 conditioner exactly under stalls" in {
    test(new SperrFp32TileConditioner) { dut =>
      val source = uint32Words(sourcePath)
      val expected = uint64Words(conditionedPath)
      val header = Files.readAllBytes(headerPath)
      val mean = ByteBuffer.wrap(header, 1, 8)
        .order(ByteOrder.LITTLE_ENDIAN).getLong()
      dut.io.in.valid.poke(false.B)
      dut.io.summary.ready.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      source.zipWithIndex.foreach { case (word, index) =>
        dut.io.in.bits.samples(0).poke(word.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == source.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      var wait = 0
      while (!dut.io.summary.valid.peek().litToBoolean && wait < 200) {
        dut.clock.step()
        wait += 1
      }
      assert(wait < 200, "conditioner summary timed out")
      dut.io.summary.bits.isConstant.expect(false.B)
      dut.io.summary.bits.sampleCount.expect(256.U)
      dut.io.summary.bits.meanOrConstantBits.expect(
        (BigInt(mean) & ((BigInt(1) << 64) - 1)).U)
      dut.io.summary.ready.poke(true.B)
      dut.clock.step()
      dut.io.summary.ready.poke(false.B)

      val observed = ArrayBuffer.empty[BigInt]
      var cycles = 0
      while (observed.size < expected.size && cycles < 10000) {
        val ready = cycles % 7 != 2 && cycles % 7 != 3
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
      assert(cycles < 10000, "conditioned replay timed out")
      assert(observed.toVector == expected)
    }
  }

  it should "publish only a constant summary and treat signed zeros as equal" in {
    test(new SperrFp32TileConditioner) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.summary.ready.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      for (index <- 0 until 256) {
        val word = if (index % 2 == 0) BigInt("80000000", 16) else BigInt(0)
        dut.io.in.bits.samples(0).poke(word.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }
      while (!dut.io.summary.valid.peek().litToBoolean) dut.clock.step()
      dut.io.summary.bits.isConstant.expect(true.B)
      dut.io.summary.bits.meanOrConstantBits.expect(bits(-0.0).U)
      dut.io.out.valid.expect(false.B)
      dut.io.summary.ready.poke(true.B)
      dut.clock.step()
      for (_ <- 0 until 10) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "reject malformed or non-finite source beats explicitly" in {
    test(new SperrFp32TileConditioner) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.summary.ready.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val invalidCases = Vector(
        (BigInt("7fc00000", 16), 1, true),
        (BigInt(0), 0, true),
        (BigInt(0), 1, false))
      invalidCases.foreach { case (word, nSamples, frameStart) =>
        dut.io.in.bits.samples(0).poke(word.U)
        dut.io.in.bits.nSamples.poke(nSamples.U)
        dut.io.in.bits.frameStart.poke(frameStart.B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        dut.io.summary.valid.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.error.valid.expect(false.B)
      }
    }
  }
}
