/*
 * ReMoZ | hpez | HpezFp32EntropyPayloadStream16x16Spec
 *
 * - Recover every official Q2 reconstructed sample through one byte stream.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer
import scala.io.Source
import scala.util.Random

/** Complete HPEZ project pre-Zstd round-trip against the official QoZ trace. */
class HpezFp32EntropyPayloadStream16x16Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  private final case class TraceSample(
      address: Int,
      reconstructedBits: BigInt)

  private def fp32Bits(value: String): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value.toDouble.toFloat) &
      0xffffffffL)

  private def inputWords: Vector[BigInt] = {
    val bytes = Files.readAllBytes(Paths.get(
      "../compressors/00_original/SPERR/test_data/16x16.float"))
    val buffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(256)(BigInt(
      java.lang.Float.floatToRawIntBits(buffer.getFloat()) & 0xffffffffL))
  }

  private def reference:
      (Map[Int, BigInt], Vector[TraceSample]) = {
    val source = Source.fromFile(
      "src/test/resources/hpez/hpez_q2_reference_trace.csv")
    try {
      val lines = source.getLines().toVector
      val bounds = lines.collect {
        case line if line.startsWith("QLEVEL,") =>
          val fields = line.split(',')
          fields(1).toInt -> BigInt(
            java.lang.Double.doubleToRawLongBits(fields(3).toDouble))
      }.toMap
      val trace = lines.collect {
        case line if line.startsWith("QTRACE,") =>
          val fields = line.split(',')
          TraceSample(fields(2).toInt, fp32Bits(fields(6)))
      }
      bounds -> trace
    } finally source.close()
  }

  behavior of "HpezFp32EntropyPayloadStreamRoundTrip16x16"

  it should "recover every official Q2 reconstructed sample through one byte stream" in {
    val words = inputWords
    val (bounds, trace) = reference
    val expected = words.toArray
    trace.foreach(sample =>
      expected(sample.address) = sample.reconstructedBits)

    test(new HpezFp32EntropyPayloadStreamRoundTrip16x16)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq(
          "--build-jobs", "1", "--output-split", "0",
          "--output-split-cfuncs", "0")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.config.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.config.bits.frameId.poke(419.U)
      (1 to 4).foreach(level =>
        dut.io.config.bits.levelErrorBoundBits(level - 1)
          .poke(bounds(level).U))
      dut.io.config.valid.poke(true.B)
      while (!dut.io.config.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      words.zipWithIndex.foreach { case (word, index) =>
        dut.io.in.bits.samples(0).poke(word.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peekBoolean()) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      val random = new Random(0x4850455a5254L)
      val observed = ArrayBuffer.empty[BigInt]
      var cycles = 0
      while ((dut.io.busy.peekBoolean() || observed.size < 256) &&
          cycles < 6000000) {
        val ready = random.nextInt(4) != 0
        dut.io.out.ready.poke(ready.B)
        if (ready && dut.io.out.valid.peekBoolean()) {
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect((observed.size == 255).B)
          observed += dut.io.out.bits.samples(0).peekInt()
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 6000000, "connected HPEZ round-trip timed out")
      assert(observed.toVector == expected.toVector)
      dut.io.busy.expect(false.B)
      dut.io.config.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
