/*
 * ReMoZ | hpez | HpezFp32PredictiveFrontEnd16x16Spec
 *
 * - Match the anchor and all 255 official stateful Q2 records.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.io.Source

/** Full stateful front-end equivalence against the pinned QoZ Q2 trace. */
class HpezFp32PredictiveFrontEnd16x16Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val inputPath =
    "../compressors/00_original/SPERR/test_data/16x16.float"
  private val tracePath =
    "src/test/resources/hpez/hpez_q2_reference_trace.csv"

  private final case class TraceSample(
      level: Int,
      address: Int,
      quantIndex: Int,
      reconstructedBits: BigInt)

  private def fp32Bits(value: String): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value.toDouble.toFloat) &
      0xffffffffL)

  private def inputWords: Vector[BigInt] = {
    val bytes = Files.readAllBytes(Paths.get(inputPath))
    require(bytes.length == 1024)
    val buffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(256)(BigInt(
      java.lang.Float.floatToRawIntBits(buffer.getFloat()) & 0xffffffffL))
  }

  private def trace: (Map[Int, BigInt], Vector[TraceSample]) = {
    val source = Source.fromFile(tracePath)
    try {
      val lines = source.getLines().toVector
      val bounds = lines.collect {
        case line if line.startsWith("QLEVEL,") =>
          val fields = line.split(',')
          fields(1).toInt -> BigInt(
            java.lang.Double.doubleToRawLongBits(fields(3).toDouble))
      }.toMap
      val samples = lines.collect {
        case line if line.startsWith("QTRACE,") =>
          val fields = line.split(',')
          TraceSample(
            fields(1).toInt,
            fields(2).toInt,
            fields(5).toInt,
            fp32Bits(fields(6)))
      }
      bounds -> samples
    } finally source.close()
  }

  behavior of "HpezFp32PredictiveFrontEnd16x16"

  it should "match the anchor and all 255 official stateful Q2 records" in {
    val words = inputWords
    val (bounds, samples) = trace
    assert(bounds.keySet == Set(1, 2, 3, 4))
    assert(samples.size == 255)

    test(new HpezFp32PredictiveFrontEnd16x16)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        // Verilator 5.020's split-build PCH aliases are incomplete on this host.
        // A single translation unit avoids that packaging defect without changing RTL.
        VerilatorFlags(Seq("--output-split", "0", "--output-split-cfuncs", "0")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.config.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.config.bits.frameId.poke(81.U)
      (1 to 4).foreach(level =>
        dut.io.config.bits.levelErrorBoundBits(level - 1)
          .poke(bounds(level).U))
      dut.io.config.valid.poke(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      words.zipWithIndex.foreach { case (word, index) =>
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.samples(0).poke(word.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 4096) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 4096, "anchor output timed out")
      dut.io.out.bits.frameId.expect(81.U)
      dut.io.out.bits.ordinal.expect(0.U)
      dut.io.out.bits.address.expect(0.U)
      dut.io.out.bits.level.expect(0.U)
      dut.io.out.bits.quantIndex.expect(0.U)
      dut.io.out.bits.reconstructedBits.expect(words.head.U)
      dut.io.out.bits.unpredictable.expect(true.B)
      dut.io.out.bits.unpredictableBits.expect(words.head.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.clock.step()

      samples.zipWithIndex.foreach { case (sample, index) =>
        cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 8192) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 8192,
          s"front-end output timed out at visit $index")
        dut.io.out.bits.frameId.expect(81.U)
        dut.io.out.bits.ordinal.expect((index + 1).U)
        dut.io.out.bits.address.expect(sample.address.U)
        dut.io.out.bits.level.expect(sample.level.U)
        dut.io.out.bits.quantIndex.expect(sample.quantIndex.U)
        dut.io.out.bits.reconstructedBits.expect(sample.reconstructedBits.U)
        dut.io.out.bits.unpredictable.expect((sample.quantIndex == 0).B)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.status.expect(StreamStatus.Success)
        dut.io.out.bits.frameStart.expect(false.B)
        dut.io.out.bits.frameEnd.expect((index == 254).B)
        dut.clock.step()
      }

      var releaseCycles = 0
      while (!dut.io.config.ready.peek().litToBoolean && releaseCycles < 32) {
        dut.clock.step()
        releaseCycles += 1
      }
      assert(releaseCycles < 32, "front end did not release its frame")
      dut.io.error.valid.expect(false.B)
    }
  }
}
