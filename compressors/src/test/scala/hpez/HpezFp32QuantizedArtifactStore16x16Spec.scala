/*
 * ReMoZ | hpez | HpezFp32QuantizedArtifactStore16x16Spec
 *
 * - Retain and independently replay every official dense and side value.
 * - Reject a noncanonical family record before generic splitting.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer
import scala.io.Source

/** Official HPEZ oracle coverage through generic dense/side BRAM retention. */
class HpezFp32QuantizedArtifactStore16x16Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val inputPath =
    "../compressors/00_original/SPERR/test_data/16x16.float"
  private val tracePath =
    "src/test/resources/hpez/hpez_q2_reference_trace.csv"

  private final case class TraceSample(
      quantIndex: Int,
      originalBits: BigInt)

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
          TraceSample(fields(5).toInt, fp32Bits(fields(3)))
      }
      bounds -> samples
    } finally source.close()
  }

  behavior of "HpezFp32QuantizedArtifactStore16x16"

  it should "retain and independently replay every official dense and side value" in {
    val words = inputWords
    val (bounds, samples) = trace
    val denseExpected = 0 +: samples.map(_.quantIndex)
    val sideExpected =
      words.head +: samples.collect {
        case sample if sample.quantIndex == 0 => sample.originalBits
      }
    val metadataExpected = (1 to 4).foldLeft(BigInt(0)) {
      case (bits, level) => bits | (bounds(level) << (64 * (level - 1)))
    }
    assert(denseExpected.size == 256)
    assert(sideExpected.size == 107)

    test(new HpezFp32QuantizedArtifactStore16x16)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq(
          "--output-split", "0", "--output-split-cfuncs", "0")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.config.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(false.B)
      dut.io.denseRead.valid.poke(false.B)
      dut.io.denseOut.ready.poke(false.B)
      dut.io.sideRead.valid.poke(false.B)
      dut.io.sideOut.ready.poke(false.B)
      dut.io.release.valid.poke(false.B)

      dut.io.config.bits.frameId.poke(81.U)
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

      var cycles = 0
      while (!dut.io.descriptor.valid.peekBoolean() && cycles < 3000000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 3000000, "artifact descriptor timed out")
      dut.io.descriptor.bits.frameId.expect(81.U)
      dut.io.descriptor.bits.denseCount.expect(256.U)
      dut.io.descriptor.bits.sideCount.expect(sideExpected.size.U)
      dut.io.descriptor.bits.metadata.expect(metadataExpected.U)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)

      val denseObserved = ArrayBuffer.empty[(Int, Boolean, Boolean, Boolean)]
      denseExpected.indices.foreach { address =>
        dut.io.denseRead.bits.poke(address.U)
        dut.io.denseRead.valid.poke(true.B)
        while (!dut.io.denseRead.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
        dut.io.denseRead.valid.poke(false.B)
        while (!dut.io.denseOut.valid.peekBoolean()) dut.clock.step()
        denseObserved += ((
          dut.io.denseOut.bits.data.peekInt().toInt,
          dut.io.denseOut.bits.needsSide.peekBoolean(),
          dut.io.denseOut.bits.frameStart.peekBoolean(),
          dut.io.denseOut.bits.frameEnd.peekBoolean()))
        dut.io.denseOut.ready.poke(true.B)
        dut.clock.step()
        dut.io.denseOut.ready.poke(false.B)
      }
      assert(denseObserved.map(_._1) == denseExpected)
      assert(denseObserved.map(_._2) ==
        denseExpected.map(_ == 0))
      assert(denseObserved.head._3 && denseObserved.last._4)
      assert(denseObserved.drop(1).forall(!_._3))
      assert(denseObserved.dropRight(1).forall(!_._4))

      val sideObserved = ArrayBuffer.empty[BigInt]
      sideExpected.indices.foreach { address =>
        dut.io.sideRead.bits.poke(address.U)
        dut.io.sideRead.valid.poke(true.B)
        while (!dut.io.sideRead.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
        dut.io.sideRead.valid.poke(false.B)
        while (!dut.io.sideOut.valid.peekBoolean()) dut.clock.step()
        sideObserved += dut.io.sideOut.bits.data.peekInt()
        dut.io.sideOut.ready.poke(true.B)
        dut.clock.step()
        dut.io.sideOut.ready.poke(false.B)
      }
      assert(sideObserved == sideExpected)

      dut.io.release.bits.poke(81.U)
      dut.io.release.valid.poke(true.B)
      while (!dut.io.release.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
      dut.io.config.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "reject a noncanonical family record before generic splitting" in {
    test(new HpezFp32EncodedSampleToDenseSideAtom16x16)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.frameId.poke(1.U)
      dut.io.in.bits.ordinal.poke(1.U)
      dut.io.in.bits.address.poke(128.U)
      dut.io.in.bits.level.poke(4.U)
      dut.io.in.bits.quantIndex.poke(7.U)
      dut.io.in.bits.reconstructedBits.poke(0.U)
      dut.io.in.bits.unpredictable.poke(false.B)
      dut.io.in.bits.unpredictableBits.poke(1.U)
      dut.io.in.bits.arithmeticExceptionFlags.poke(0.U)
      dut.io.in.bits.isValid.poke(true.B)
      dut.io.in.bits.status.poke(StreamStatus.Success)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
    }
  }
}
