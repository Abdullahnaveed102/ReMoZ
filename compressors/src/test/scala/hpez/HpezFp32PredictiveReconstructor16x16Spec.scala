/*
 * ReMoZ | hpez | HpezFp32PredictiveReconstructor16x16Spec
 *
 * - Recover all 256 official Q2 values in raster order.
 * - Reject a raw-side count inconsistent with the decoded indices.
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
import scala.util.Random

/** Full inverse equivalence against the pinned official QoZ Q2 trace. */
class HpezFp32PredictiveReconstructor16x16Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val inputPath =
    "../compressors/00_original/SPERR/test_data/16x16.float"
  private val tracePath =
    "src/test/resources/hpez/hpez_q2_reference_trace.csv"

  private final case class TraceSample(
      level: Int,
      address: Int,
      originalBits: BigInt,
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
            fp32Bits(fields(3)),
            fields(5).toInt,
            fp32Bits(fields(6)))
      }
      bounds -> samples
    } finally source.close()
  }

  behavior of "HpezFp32PredictiveReconstructor16x16"

  it should "recover all 256 official Q2 values in raster order" in {
    val words = inputWords
    val (bounds, samples) = trace
    val indices = 0 +: samples.map(_.quantIndex)
    val rawSides = words.head +: samples.collect {
      case sample if sample.quantIndex == 0 => sample.originalBits
    }
    val expected = Array.fill[BigInt](256)(0)
    expected(0) = words.head
    samples.foreach(sample => expected(sample.address) = sample.reconstructedBits)
    assert(samples.size == 255)
    assert(rawSides.size == 107)

    test(new HpezFp32PredictiveReconstructor16x16)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq(
          "--output-split", "0", "--output-split-cfuncs", "0")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.config.valid.poke(false.B)
      dut.io.indices.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.config.bits.frameId.poke(83.U)
      (1 to 4).foreach(level =>
        dut.io.config.bits.levelErrorBoundBits(level - 1)
          .poke(bounds(level).U))
      dut.io.config.bits.unpredictableCount.poke(rawSides.size.U)
      dut.io.config.valid.poke(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      var sideIndex = 0
      indices.zipWithIndex.foreach { case (index, ordinal) =>
        val needsSide = index == 0
        dut.io.indices.bits.symbol.poke(index.U)
        dut.io.indices.bits.frameStart.poke((ordinal == 0).B)
        dut.io.indices.bits.frameEnd.poke((ordinal == 255).B)
        dut.io.indices.valid.poke(true.B)
        dut.io.unpredictable.valid.poke(needsSide.B)
        if (needsSide) {
          dut.io.unpredictable.bits.data.poke(rawSides(sideIndex).U)
        } else {
          dut.io.unpredictable.bits.data.poke(0.U)
        }
        var cycles = 0
        var indexAccepted = false
        var sideAccepted = !needsSide
        while ((!indexAccepted || !sideAccepted) && cycles < 100000) {
          if (!indexAccepted &&
              dut.io.indices.ready.peek().litToBoolean) {
            indexAccepted = true
          }
          if (needsSide && !sideAccepted &&
              dut.io.unpredictable.ready.peek().litToBoolean) {
            sideAccepted = true
          }
          dut.clock.step()
          if (indexAccepted) {
            dut.io.indices.valid.poke(false.B)
          }
          if (sideAccepted) {
            dut.io.unpredictable.valid.poke(false.B)
          }
          cycles += 1
        }
        assert(cycles < 100000, s"index $ordinal timed out")
        assert(indexAccepted, s"index $ordinal was not accepted")
        if (needsSide) {
          assert(sideAccepted, s"side value $sideIndex was not accepted")
          sideIndex += 1
        }
      }
      assert(sideIndex == rawSides.size)

      val random = new Random(0x4850455a524543L)
      expected.indices.foreach { address =>
        var cycles = 0
        var accepted = false
        while (!accepted && cycles < 100000) {
          val ready = random.nextBoolean()
          dut.io.out.ready.poke(ready.B)
          if (dut.io.out.valid.peek().litToBoolean) {
            dut.io.out.bits.samples(0).expect(expected(address).U)
            dut.io.out.bits.nSamples.expect(1.U)
            dut.io.out.bits.frameStart.expect((address == 0).B)
            dut.io.out.bits.frameEnd.expect((address == 255).B)
            accepted = ready
          }
          dut.clock.step()
          cycles += 1
        }
        assert(accepted, s"raster output $address timed out")
      }
      dut.io.out.ready.poke(false.B)

      var releaseCycles = 0
      while (dut.io.busy.peek().litToBoolean && releaseCycles < 32) {
        dut.clock.step()
        releaseCycles += 1
      }
      assert(releaseCycles < 32, "reconstructor did not release its frame")
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "reject a raw-side count inconsistent with the decoded indices" in {
    test(new HpezFp32PredictiveReconstructor16x16) { dut =>
      dut.io.config.valid.poke(false.B)
      dut.io.indices.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.config.bits.frameId.poke(84.U)
      val bounds = Seq(
        BigInt("3f016345785d8a9a", 16),
        BigInt("3f0745d1745d1746", 16),
        BigInt("3f0d208a5a912e32", 16),
        BigInt("3f1179ec9cbd821e", 16))
      bounds.zipWithIndex.foreach { case (bound, index) =>
        dut.io.config.bits.levelErrorBoundBits(index).poke(bound.U)
      }
      // The anchor consumes one side word, so zero is never a legal count.
      dut.io.config.bits.unpredictableCount.poke(0.U)
      dut.io.config.valid.poke(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.busy.expect(false.B)
      dut.io.config.ready.expect(true.B)
    }
  }
}
