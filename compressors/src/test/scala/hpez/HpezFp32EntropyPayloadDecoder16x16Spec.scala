/*
 * ReMoZ | hpez | HpezFp32EntropyPayloadDecoder16x16Spec
 *
 * - Decode a compact tree and payload into the official raster tile.
 * - Reset both child reservations after an inconsistent byte count.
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
import scala.util.Random

/** Entropy-byte through predictive-reconstruction proof on the QoZ oracle tile. */
class HpezFp32EntropyPayloadDecoder16x16Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  private val inputPath =
    "../compressors/00_original/SPERR/test_data/16x16.float"
  private val tracePath =
    "src/test/resources/hpez/hpez_q2_reference_trace.csv"

  private sealed trait Tree
  private final case class Leaf(symbol: Int) extends Tree
  private final case class Branch(left: Tree, right: Tree) extends Tree
  private final case class TraceSample(
      address: Int,
      originalBits: BigInt,
      quantIndex: Int,
      reconstructedBits: BigInt)

  private def fp32Bits(value: String): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value.toDouble.toFloat) &
      0xffffffffL)

  private def inputWords: Vector[BigInt] = {
    val bytes = Files.readAllBytes(Paths.get(inputPath))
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
            fields(2).toInt,
            fp32Bits(fields(3)),
            fields(5).toInt,
            fp32Bits(fields(6)))
      }
      bounds -> samples
    } finally source.close()
  }

  private def balanced(symbols: Vector[Int]): Tree = {
    require(symbols.nonEmpty)
    if (symbols.size == 1) Leaf(symbols.head)
    else {
      val middle = symbols.size / 2
      Branch(balanced(symbols.take(middle)), balanced(symbols.drop(middle)))
    }
  }

  private def treeBytes(tree: Tree): Vector[Int] = tree match {
    case Leaf(symbol) =>
      Vector(1, symbol & 0xff, (symbol >> 8) & 0xff)
    case Branch(left, right) =>
      Vector(0) ++ treeBytes(left) ++ treeBytes(right)
  }

  private def codes(tree: Tree): Map[Int, Vector[Int]] = {
    def walk(node: Tree, prefix: Vector[Int]): Vector[(Int, Vector[Int])] =
      node match {
        case Leaf(symbol) => Vector(symbol -> prefix)
        case Branch(left, right) =>
          walk(left, prefix :+ 0) ++ walk(right, prefix :+ 1)
      }
    walk(tree, Vector.empty).toMap
  }

  private def packedBits(bits: Vector[Int]): Vector[Int] =
    bits.grouped(8).map { group =>
      group.zipWithIndex.foldLeft(0) { case (byte, (bit, position)) =>
        byte | (bit << (7 - position))
      }
    }.toVector

  behavior of "HpezFp32EntropyPayloadDecoder16x16"

  it should "decode a compact tree and payload into the official raster tile" in {
    val words = inputWords
    val (bounds, samples) = trace
    val indices = 0 +: samples.map(_.quantIndex)
    val symbols = indices.distinct.sorted
    val tree = balanced(symbols)
    val serializedTree = treeBytes(tree)
    val codebook = codes(tree)
    val entropyBits = indices.flatMap(codebook)
    val entropyBytes = packedBits(entropyBits)
    val rawSides = words.head +: samples.collect {
      case sample if sample.quantIndex == 0 => sample.originalBits
    }
    val expected = Array.fill[BigInt](256)(0)
    expected(0) = words.head
    samples.foreach(sample => expected(sample.address) = sample.reconstructedBits)
    assert(symbols.size == 150)
    assert(serializedTree.size == 599)
    assert(rawSides.size == 107)

    test(new HpezFp32EntropyPayloadDecoder16x16)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq(
          "--output-split", "0", "--output-split-cfuncs", "0")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.config.valid.poke(false.B)
      dut.io.treeBytes.valid.poke(false.B)
      dut.io.entropyBytes.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.config.bits.frameId.poke(93.U)
      dut.io.config.bits.leafCount.poke(symbols.size.U)
      dut.io.config.bits.treeByteCount.poke(serializedTree.size.U)
      dut.io.config.bits.entropyBitCount.poke(entropyBits.size.U)
      dut.io.config.bits.entropyByteCount.poke(entropyBytes.size.U)
      (1 to 4).foreach(level =>
        dut.io.config.bits.levelErrorBoundBits(level - 1)
          .poke(bounds(level).U))
      dut.io.config.bits.unpredictableCount.poke(rawSides.size.U)
      dut.io.config.valid.poke(true.B)
      var configCycles = 0
      while (!dut.io.config.ready.peekBoolean() && configCycles < 32) {
        dut.clock.step()
        configCycles += 1
      }
      assert(configCycles < 32)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      serializedTree.zipWithIndex.foreach { case (byte, index) =>
        dut.io.treeBytes.bits.data.poke(byte.U)
        dut.io.treeBytes.bits.nBytes.poke(1.U)
        dut.io.treeBytes.bits.frameStart.poke((index == 0).B)
        dut.io.treeBytes.bits.frameEnd.poke(
          (index == serializedTree.size - 1).B)
        dut.io.treeBytes.valid.poke(true.B)
        while (!dut.io.treeBytes.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
        dut.io.treeBytes.valid.poke(false.B)
      }

      val random = new Random(0x4850455a504159L)
      val observed = ArrayBuffer.empty[BigInt]
      var byteIndex = 0
      var sideIndex = 0
      var cycles = 0
      while (observed.size < 256 && cycles < 1000000) {
        val haveByte = byteIndex < entropyBytes.size
        dut.io.entropyBytes.valid.poke(haveByte.B)
        if (haveByte) {
          dut.io.entropyBytes.bits.data.poke(entropyBytes(byteIndex).U)
          dut.io.entropyBytes.bits.nBytes.poke(1.U)
          dut.io.entropyBytes.bits.frameStart.poke((byteIndex == 0).B)
          dut.io.entropyBytes.bits.frameEnd.poke(
            (byteIndex == entropyBytes.size - 1).B)
        }
        val haveSide = sideIndex < rawSides.size
        dut.io.unpredictable.valid.poke(haveSide.B)
        if (haveSide)
          dut.io.unpredictable.bits.data.poke(rawSides(sideIndex).U)
        val outReady = random.nextInt(4) != 0
        dut.io.out.ready.poke(outReady.B)

        val byteFire = haveByte && dut.io.entropyBytes.ready.peekBoolean()
        val sideFire = haveSide && dut.io.unpredictable.ready.peekBoolean()
        val outFire = outReady && dut.io.out.valid.peekBoolean()
        if (outFire) {
          val address = observed.size
          dut.io.out.bits.samples(0).expect(expected(address).U)
          dut.io.out.bits.frameStart.expect((address == 0).B)
          dut.io.out.bits.frameEnd.expect((address == 255).B)
          observed += dut.io.out.bits.samples(0).peek().litValue
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (byteFire) byteIndex += 1
        if (sideFire) sideIndex += 1
        cycles += 1
      }
      assert(cycles < 1000000)
      assert(byteIndex == entropyBytes.size)
      assert(sideIndex == rawSides.size)
      assert(observed.toVector == expected.toVector)
      dut.io.entropyBytes.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step(3)
      dut.io.busy.expect(false.B)
    }
  }

  it should "reset both child reservations after an inconsistent byte count" in {
    test(new HpezFp32EntropyPayloadDecoder16x16) { dut =>
      dut.io.config.valid.poke(false.B)
      dut.io.treeBytes.valid.poke(false.B)
      dut.io.entropyBytes.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.config.bits.frameId.poke(94.U)
      dut.io.config.bits.leafCount.poke(2.U)
      dut.io.config.bits.treeByteCount.poke(7.U)
      dut.io.config.bits.entropyBitCount.poke(256.U)
      dut.io.config.bits.entropyByteCount.poke(31.U)
      val bounds = Seq(
        BigInt("3f016345785d8a9a", 16),
        BigInt("3f0745d1745d1746", 16),
        BigInt("3f0d208a5a912e32", 16),
        BigInt("3f1179ec9cbd821e", 16))
      bounds.zipWithIndex.foreach { case (bound, index) =>
        dut.io.config.bits.levelErrorBoundBits(index).poke(bound.U)
      }
      dut.io.config.bits.unpredictableCount.poke(1.U)
      dut.io.config.valid.poke(true.B)
      dut.io.config.ready.expect(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step(3)
      dut.io.busy.expect(false.B)
      dut.io.config.ready.expect(true.B)
    }
  }
}
