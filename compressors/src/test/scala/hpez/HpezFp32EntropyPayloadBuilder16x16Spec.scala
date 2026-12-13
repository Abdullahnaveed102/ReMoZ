/*
 * ReMoZ | hpez | HpezFp32EntropyPayloadBuilder16x16Spec
 *
 * - Build exact compact-tree entropy and raw-side sections.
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

/** Official HPEZ trace coverage through every project forward payload section. */
class HpezFp32EntropyPayloadBuilder16x16Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  private val annotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq(
      "--build-jobs", "1", "--output-split", "0",
      "--output-split-cfuncs", "0")))

  private sealed trait Tree
  private final case class Leaf(symbol: Int) extends Tree
  private final case class Branch(left: Tree, right: Tree) extends Tree
  private final case class TraceSample(index: Int, originalBits: BigInt)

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
          TraceSample(fields(5).toInt, fp32Bits(fields(3)))
      }
      bounds -> trace
    } finally source.close()
  }

  private def parseTree(bytes: Vector[Int]): Tree = {
    var cursor = 0
    def parse(): Tree = {
      val tag = bytes(cursor)
      cursor += 1
      if (tag == 0) Branch(parse(), parse())
      else {
        assert(tag == 1)
        val symbol = bytes(cursor) | (bytes(cursor + 1) << 8)
        cursor += 2
        Leaf(symbol)
      }
    }
    val tree = parse()
    assert(cursor == bytes.size)
    tree
  }

  private def decode(
      tree: Tree,
      bytes: Vector[Int],
      bitCount: Int): Vector[Int] = {
    val out = ArrayBuffer.empty[Int]
    var current = tree
    (0 until bitCount).foreach { index =>
      val bit = (bytes(index / 8) >> (7 - index % 8)) & 1
      current match {
        case Branch(left, right) =>
          current = if (bit == 0) left else right
          current match {
            case Leaf(symbol) =>
              out += symbol
              current = tree
            case _ =>
          }
        case Leaf(_) => fail("unexpected single-leaf HPEZ reference tree")
      }
    }
    assert(current eq tree)
    out.toVector
  }

  private def initialize(dut: HpezFp32EntropyPayloadBuilder16x16): Unit = {
    dut.io.config.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.treeBytes.ready.poke(false.B)
    dut.io.entropyBytes.ready.poke(false.B)
    dut.io.unpredictableBytes.ready.poke(false.B)
  }

  behavior of "HpezFp32EntropyPayloadBuilder16x16"

  it should "build exact compact-tree entropy and raw-side sections" in {
    val words = inputWords
    val (bounds, trace) = reference
    val symbols = 0 +: trace.map(_.index)
    val sideWords = words.head +: trace.collect {
      case sample if sample.index == 0 => sample.originalBits
    }
    assert(symbols.size == 256 && symbols.distinct.size == 150)
    assert(sideWords.size == 107)

    test(new HpezFp32EntropyPayloadBuilder16x16)
      .withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      dut.clock.step()

      dut.io.config.bits.frameId.poke(317.U)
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
      while (!dut.io.descriptor.valid.peekBoolean() && cycles < 4000000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 4000000, "payload analysis timed out")
      dut.io.descriptor.bits.frameId.expect(317.U)
      dut.io.descriptor.bits.sampleCount.expect(256.U)
      dut.io.descriptor.bits.huffmanEntryCount.expect(150.U)
      dut.io.descriptor.bits.huffmanNodeCount.expect(299.U)
      dut.io.descriptor.bits.treeByteCount.expect(599.U)
      dut.io.descriptor.bits.entropyBitCount.expect(1341.U)
      dut.io.descriptor.bits.entropyByteCount.expect(168.U)
      dut.io.descriptor.bits.unpredictableCount.expect(107.U)
      dut.io.descriptor.bits.unpredictableByteCount.expect(428.U)
      (1 to 4).foreach(level =>
        dut.io.descriptor.bits.levelErrorBoundBits(level - 1)
          .expect(bounds(level).U))
      dut.clock.step(3)
      dut.io.descriptor.bits.entropyBitCount.expect(1341.U)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)

      val random = new Random(0x4850455a504159L)
      val treeBytes = ArrayBuffer.empty[Int]
      val entropyBytes = ArrayBuffer.empty[Int]
      val sideBytes = ArrayBuffer.empty[Int]
      cycles = 0
      while (dut.io.busy.peekBoolean() && cycles < 4000000) {
        val treeReady = random.nextInt(4) != 0
        val entropyReady = random.nextInt(4) != 0
        val sideReady = random.nextInt(4) != 0
        dut.io.treeBytes.ready.poke(treeReady.B)
        dut.io.entropyBytes.ready.poke(entropyReady.B)
        dut.io.unpredictableBytes.ready.poke(sideReady.B)
        val treeFire = treeReady && dut.io.treeBytes.valid.peekBoolean()
        val entropyFire =
          entropyReady && dut.io.entropyBytes.valid.peekBoolean()
        val sideFire =
          sideReady && dut.io.unpredictableBytes.valid.peekBoolean()
        if (treeFire) {
          dut.io.treeBytes.bits.nBytes.expect(1.U)
          dut.io.treeBytes.bits.frameStart.expect(treeBytes.isEmpty.B)
          treeBytes += dut.io.treeBytes.bits.data.peekInt().toInt
        }
        if (entropyFire) {
          dut.io.entropyBytes.bits.nBytes.expect(1.U)
          dut.io.entropyBytes.bits.frameStart.expect(entropyBytes.isEmpty.B)
          entropyBytes += dut.io.entropyBytes.bits.data.peekInt().toInt
        }
        if (sideFire) {
          dut.io.unpredictableBytes.bits.nBytes.expect(1.U)
          dut.io.unpredictableBytes.bits.frameStart.expect(sideBytes.isEmpty.B)
          sideBytes += dut.io.unpredictableBytes.bits.data.peekInt().toInt
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 4000000, "payload streaming timed out")
      assert(treeBytes.size == 599)
      assert(entropyBytes.size == 168)
      assert(sideBytes.size == 428)
      val expectedSideBytes = sideWords.flatMap { word =>
        (0 until 4).map(byte => ((word >> (8 * byte)) & 0xff).toInt)
      }
      assert(sideBytes.toVector == expectedSideBytes)
      assert(decode(parseTree(treeBytes.toVector),
        entropyBytes.toVector, 1341) == symbols)
      dut.io.config.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
