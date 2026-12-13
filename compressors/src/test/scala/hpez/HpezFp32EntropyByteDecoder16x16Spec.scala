/*
 * ReMoZ | hpez | HpezFp32EntropyByteDecoder16x16Spec
 *
 * - Decode 256 indices through a 150-leaf compact tree under stalls.
 * - Reject inconsistent entropy byte counts before consuming input.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Large-alphabet reciprocal check for HPEZ's project Huffman byte grammar. */
class HpezFp32EntropyByteDecoder16x16Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  private val annotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--build-jobs", "1")))

  private sealed trait Tree
  private final case class Leaf(symbol: Int) extends Tree
  private final case class Branch(left: Tree, right: Tree) extends Tree

  private def balanced(first: Int, end: Int): Tree = {
    require(first < end)
    if (end - first == 1) Leaf(first)
    else {
      val middle = first + (end - first) / 2
      Branch(balanced(first, middle), balanced(middle, end))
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

  private def initialize(dut: HpezFp32EntropyByteDecoder16x16): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.treeBytes.valid.poke(false.B)
    dut.io.entropyBytes.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  behavior of "HpezFp32EntropyByteDecoder16x16"

  it should "decode 256 indices through a 150-leaf compact tree under stalls" in {
    val tree = balanced(0, 150)
    val serializedTree = treeBytes(tree)
    val codebook = codes(tree)
    val symbols = Vector.tabulate(256)(index => (index * 37) % 150)
    val bits = symbols.flatMap(codebook)
    val payload = packedBits(bits)
    assert(serializedTree.size == 599)
    assert(bits.nonEmpty && bits.size <= 4096)
    assert(payload.size == (bits.size + 7) / 8)

    test(new HpezFp32EntropyByteDecoder16x16)
      .withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      dut.clock.step()

      dut.io.cfg.bits.frameId.poke(91.U)
      dut.io.cfg.bits.leafCount.poke(150.U)
      dut.io.cfg.bits.treeByteCount.poke(serializedTree.size.U)
      dut.io.cfg.bits.entropyBitCount.poke(bits.size.U)
      dut.io.cfg.bits.entropyByteCount.poke(payload.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val random = new Random(0x48445a)
      val observed = ArrayBuffer.empty[Int]
      var treeIndex = 0
      var payloadIndex = 0
      var completeSeen = false
      var cycles = 0
      while (!completeSeen && cycles < 200000) {
        dut.io.treeBytes.valid.poke((treeIndex < serializedTree.size).B)
        if (treeIndex < serializedTree.size) {
          dut.io.treeBytes.bits.data.poke(serializedTree(treeIndex).U)
          dut.io.treeBytes.bits.nBytes.poke(1.U)
          dut.io.treeBytes.bits.frameStart.poke((treeIndex == 0).B)
          dut.io.treeBytes.bits.frameEnd.poke(
            (treeIndex == serializedTree.size - 1).B)
        }
        dut.io.entropyBytes.valid.poke((payloadIndex < payload.size).B)
        if (payloadIndex < payload.size) {
          dut.io.entropyBytes.bits.data.poke(payload(payloadIndex).U)
          dut.io.entropyBytes.bits.nBytes.poke(1.U)
          dut.io.entropyBytes.bits.frameStart.poke((payloadIndex == 0).B)
          dut.io.entropyBytes.bits.frameEnd.poke(
            (payloadIndex == payload.size - 1).B)
        }
        val outReady = random.nextInt(4) != 0
        dut.io.out.ready.poke(outReady.B)

        val treeFire =
          dut.io.treeBytes.valid.peekBoolean() &&
            dut.io.treeBytes.ready.peekBoolean()
        val payloadFire =
          dut.io.entropyBytes.valid.peekBoolean() &&
            dut.io.entropyBytes.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean() && outReady
        val outEnds = outFire && dut.io.out.bits.frameEnd.peekBoolean()
        if (outFire) {
          val position = observed.size
          dut.io.out.bits.frameStart.expect((position == 0).B)
          dut.io.out.bits.frameEnd.expect((position == 255).B)
          observed += dut.io.out.bits.symbol.peek().litValue.toInt
        }
        if (dut.io.complete.valid.peekBoolean()) {
          dut.io.complete.bits.expect(91.U)
          assert(outEnds)
          completeSeen = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (treeFire) treeIndex += 1
        if (payloadFire) payloadIndex += 1
        cycles += 1
      }
      assert(cycles < 200000)
      assert(completeSeen)
      assert(treeIndex == serializedTree.size)
      assert(payloadIndex == payload.size)
      assert(observed.toVector == symbols)
      dut.io.treeBytes.valid.poke(false.B)
      dut.io.entropyBytes.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject inconsistent entropy byte counts before consuming input" in {
    test(new HpezFp32EntropyByteDecoder16x16)
      .withAnnotations(annotations) { dut =>
      initialize(dut)
      dut.clock.step()
      dut.io.cfg.bits.frameId.poke(3.U)
      dut.io.cfg.bits.leafCount.poke(2.U)
      dut.io.cfg.bits.treeByteCount.poke(7.U)
      dut.io.cfg.bits.entropyBitCount.poke(256.U)
      dut.io.cfg.bits.entropyByteCount.poke(31.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.treeBytes.ready.expect(false.B)
      dut.io.entropyBytes.ready.expect(false.B)
      // The wrapper deliberately holds busy through its one-cycle child reset.
      dut.clock.step(2)
      dut.io.busy.expect(false.B)
    }
  }
}
