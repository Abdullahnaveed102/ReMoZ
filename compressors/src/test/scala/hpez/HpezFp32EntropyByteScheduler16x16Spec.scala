/*
 * ReMoZ | hpez | HpezFp32EntropyByteScheduler16x16Spec
 *
 * - Emit a coherent compact tree and exact official-frame payload.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.io.Source
import scala.util.Random

/**
  * Full official-frame check of HPEZ's compact project Huffman byte boundary.
  *
  * The test independently parses the emitted preorder record, derives its
  * codes, and decodes the emitted MSB payload. This checks tree/payload
  * coherence rather than claiming byte identity with QoZ's container-specific
  * in-memory tree arrays.
  */
class HpezFp32EntropyByteScheduler16x16Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  private val annotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--build-jobs", "1")))

  private sealed trait Tree
  private final case class Leaf(symbol: Int) extends Tree
  private final case class Branch(left: Tree, right: Tree) extends Tree

  private def parseTree(bytes: Vector[Int]): (Tree, Int, Int) = {
    var cursor = 0
    var nodes = 0
    def parse(): Tree = {
      assert(cursor < bytes.size)
      val tag = bytes(cursor)
      cursor += 1
      nodes += 1
      tag match {
        case 0 => Branch(parse(), parse())
        case 1 =>
          assert(cursor + 1 < bytes.size)
          val symbol = bytes(cursor) | (bytes(cursor + 1) << 8)
          cursor += 2
          Leaf(symbol)
        case other => fail(s"invalid compact-tree tag $other at byte ${cursor - 1}")
      }
    }
    val tree = parse()
    assert(cursor == bytes.size)
    (tree, nodes, cursor)
  }

  private def codebook(tree: Tree): Map[Int, Vector[Int]] = {
    def visit(node: Tree, prefix: Vector[Int]): Vector[(Int, Vector[Int])] =
      node match {
        case Leaf(symbol) => Vector(symbol -> prefix)
        case Branch(left, right) =>
          visit(left, prefix :+ 0) ++ visit(right, prefix :+ 1)
      }
    visit(tree, Vector.empty).toMap
  }

  private def decode(
      tree: Tree,
      bytes: Vector[Int],
      bitCount: Int,
      symbolCount: Int
  ): Vector[Int] = {
    val bits = (0 until bitCount).map { index =>
      (bytes(index / 8) >> (7 - index % 8)) & 1
    }
    val out = ArrayBuffer.empty[Int]
    var current = tree
    bits.foreach { bit =>
      current match {
        case Branch(left, right) =>
          current = if (bit == 0) left else right
          current match {
            case Leaf(symbol) =>
              out += symbol
              current = tree
            case _ =>
          }
        case Leaf(_) => fail("nontrivial HPEZ tree unexpectedly started at a leaf")
      }
    }
    assert(out.size == symbolCount)
    assert(current eq tree)
    out.toVector
  }

  private def initialize(dut: HpezFp32EntropyByteScheduler16x16): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.denseRead.ready.poke(true.B)
    dut.io.denseIn.valid.poke(false.B)
    dut.io.artifact.ready.poke(true.B)
    dut.io.entropy.ready.poke(true.B)
    dut.io.reuse.valid.poke(false.B)
    dut.io.treeBytes.ready.poke(false.B)
    dut.io.entropyBytes.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  behavior of "HpezFp32EntropyByteScheduler16x16"

  it should "emit a coherent compact tree and exact official-frame payload" in {
    val source = Source.fromFile(
      "src/test/resources/hpez/hpez_q2_reference_trace.csv")
    val symbols = try {
      0 +: source.getLines().collect {
        case line if line.startsWith("QTRACE,") =>
          line.split(',')(5).toInt
      }.toVector
    } finally source.close()
    val sideCount = symbols.count(_ == 0)
    assert(symbols.size == 256)
    assert(symbols.distinct.size == 150)
    assert(sideCount == 107)

    test(new HpezFp32EntropyByteScheduler16x16)
      .withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      dut.clock.step()

      val frameId = 211
      val bounds = Vector(
        BigInt("3f016345785d8a9a", 16),
        BigInt("3f0745d1745d1746", 16),
        BigInt("3f0d208a5a912e32", 16),
        BigInt("3f1179ec9cbd821e", 16))
      val metadata = bounds.zipWithIndex.map { case (bits, lane) =>
        bits << (64 * lane)
      }.reduce(_ | _)

      dut.io.descriptor.bits.frameId.poke(frameId.U)
      dut.io.descriptor.bits.denseCount.poke(256.U)
      dut.io.descriptor.bits.sideCount.poke(sideCount.U)
      dut.io.descriptor.bits.metadata.poke(metadata.U)
      dut.io.descriptor.valid.poke(true.B)
      while (!dut.io.descriptor.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      var pendingAddress: Option[Int] = None
      var entropyBits = -1
      var artifactSeen = false
      var reads = Vector.empty[Int]
      var cycles = 0
      while (entropyBits < 0 && cycles < 2000000) {
        dut.io.denseIn.valid.poke(pendingAddress.nonEmpty.B)
        pendingAddress.foreach { address =>
          dut.io.denseIn.bits.data.poke(symbols(address).U)
          dut.io.denseIn.bits.needsSide.poke((symbols(address) == 0).B)
          dut.io.denseIn.bits.frameStart.poke((address == 0).B)
          dut.io.denseIn.bits.frameEnd.poke((address == 255).B)
        }
        val requestFire =
          dut.io.denseRead.valid.peekBoolean() &&
            dut.io.denseRead.ready.peekBoolean()
        val requested = dut.io.denseRead.bits.peek().litValue.toInt
        val responseFire =
          dut.io.denseIn.valid.peekBoolean() &&
            dut.io.denseIn.ready.peekBoolean()
        if (dut.io.artifact.valid.peekBoolean()) {
          dut.io.artifact.bits.entryCount.expect(150.U)
          dut.io.artifact.bits.nodeCount.expect(299.U)
          artifactSeen = true
        }
        if (dut.io.entropy.valid.peekBoolean()) {
          entropyBits = dut.io.entropy.bits.bitCount.peek().litValue.toInt
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (responseFire) pendingAddress = None
        if (requestFire) {
          assert(pendingAddress.isEmpty)
          pendingAddress = Some(requested)
          reads :+= requested
        }
        cycles += 1
      }
      assert(cycles < 2000000)
      assert(artifactSeen)
      assert(entropyBits == 1341)
      assert(reads == (0 until 256).toVector)

      dut.io.denseIn.valid.poke(false.B)
      dut.io.reuse.bits.frameId.poke(frameId.U)
      dut.io.reuse.bits.encode.poke(true.B)
      dut.io.reuse.valid.poke(true.B)
      while (!dut.io.reuse.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.reuse.valid.poke(false.B)

      val random = new Random(0x4850455a)
      val treeBytes = ArrayBuffer.empty[Int]
      val payloadBytes = ArrayBuffer.empty[Int]
      pendingAddress = None
      reads = Vector.empty
      var completeSeen = false
      var releaseAccepted = false
      dut.io.release.bits.poke(frameId.U)
      dut.io.release.valid.poke(true.B)
      cycles = 0
      while (!releaseAccepted && cycles < 2000000) {
        val treeReady = random.nextInt(4) != 0
        val payloadReady = random.nextInt(4) != 0
        dut.io.treeBytes.ready.poke(treeReady.B)
        dut.io.entropyBytes.ready.poke(payloadReady.B)
        dut.io.denseIn.valid.poke(pendingAddress.nonEmpty.B)
        pendingAddress.foreach { address =>
          dut.io.denseIn.bits.data.poke(symbols(address).U)
          dut.io.denseIn.bits.needsSide.poke((symbols(address) == 0).B)
          dut.io.denseIn.bits.frameStart.poke((address == 0).B)
          dut.io.denseIn.bits.frameEnd.poke((address == 255).B)
        }

        val requestFire =
          dut.io.denseRead.valid.peekBoolean() &&
            dut.io.denseRead.ready.peekBoolean()
        val requested = dut.io.denseRead.bits.peek().litValue.toInt
        val responseFire =
          dut.io.denseIn.valid.peekBoolean() &&
            dut.io.denseIn.ready.peekBoolean()
        val treeFire = dut.io.treeBytes.valid.peekBoolean() && treeReady
        val payloadFire =
          dut.io.entropyBytes.valid.peekBoolean() && payloadReady
        val payloadEnds = payloadFire &&
          dut.io.entropyBytes.bits.frameEnd.peekBoolean()
        val releaseFire =
          dut.io.release.valid.peekBoolean() &&
            dut.io.release.ready.peekBoolean()

        if (treeFire) {
          dut.io.treeBytes.bits.nBytes.expect(1.U)
          dut.io.treeBytes.bits.frameStart.expect(treeBytes.isEmpty.B)
          treeBytes += dut.io.treeBytes.bits.data.peek().litValue.toInt
        }
        if (payloadFire) {
          dut.io.entropyBytes.bits.nBytes.expect(1.U)
          dut.io.entropyBytes.bits.frameStart.expect(payloadBytes.isEmpty.B)
          payloadBytes += dut.io.entropyBytes.bits.data.peek().litValue.toInt
        }
        if (dut.io.complete.valid.peekBoolean()) {
          dut.io.complete.bits.expect(frameId.U)
          assert(payloadEnds)
          completeSeen = true
        }
        if (!completeSeen) dut.io.release.ready.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (responseFire) pendingAddress = None
        if (requestFire) {
          assert(pendingAddress.isEmpty)
          pendingAddress = Some(requested)
          reads :+= requested
        }
        if (releaseFire) releaseAccepted = true
        cycles += 1
      }
      assert(cycles < 2000000)
      assert(completeSeen && releaseAccepted)
      assert(reads == (0 until 256).toVector)
      assert(treeBytes.size == 599)
      assert(payloadBytes.size == 168)

      val (tree, nodeCount, consumedTreeBytes) =
        parseTree(treeBytes.toVector)
      assert(nodeCount == 299)
      assert(consumedTreeBytes == 599)
      val codes = codebook(tree)
      assert(codes.keySet == symbols.toSet)
      assert(symbols.map(codes).map(_.size).sum == entropyBits)
      assert(decode(
        tree, payloadBytes.toVector, entropyBits, symbols.size) == symbols)
      val unusedLowBits = 8 - (entropyBits % 8)
      assert(unusedLowBits == 3)
      assert((payloadBytes.last & ((1 << unusedLowBits) - 1)) == 0)

      dut.io.release.valid.poke(false.B)
      dut.clock.step(2)
      dut.io.busy.expect(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
