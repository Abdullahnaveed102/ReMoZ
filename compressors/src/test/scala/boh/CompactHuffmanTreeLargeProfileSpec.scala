/*
 * ReMoZ | boh | CompactHuffmanTreeLargeProfileSpec
 *
 * - Validate and replay a 150-leaf UInt16 tree.
 */

package modularhwcomp.formats.blockoffsethuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Exercises the reusable compact parser above the former 128-leaf ceiling. */
class CompactHuffmanTreeLargeProfileSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  private final case class Node(
      terminal: Boolean,
      left: Int,
      right: Int,
      symbol: Int)

  private def balancedBytes(first: Int, end: Int): Vector[Int] = {
    require(first < end)
    if (end - first == 1)
      Vector(1, first & 0xff, (first >> 8) & 0xff)
    else {
      val middle = first + (end - first) / 2
      Vector(0) ++ balancedBytes(first, middle) ++
        balancedBytes(middle, end)
    }
  }

  behavior of "BlockOffsetHuffmanTreeParser large generic profile"

  it should "validate and replay a 150-leaf UInt16 tree" in {
    val bytes = balancedBytes(0, 150)
    assert(bytes.size == 599)

    test(new BlockOffsetHuffmanTreeParser(
      sampleBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 16,
      frameIdBits = 16,
      symbolBits = 16)).withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--build-jobs", "1")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.info.ready.poke(false.B)
      dut.io.node.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frameId.poke(73.U)
      dut.io.cfg.bits.symbolCount.poke(256.U)
      dut.io.cfg.bits.leafCount.poke(150.U)
      dut.io.cfg.bits.treeBytes.poke(bytes.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var index = 0
      var cycles = 0
      while (index < bytes.size && cycles < 100000) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(bytes(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
        val fire = dut.io.in.ready.peekBoolean()
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (fire) index += 1
        cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      assert(index == bytes.size)
      assert(cycles < 100000)

      while (!dut.io.info.valid.peekBoolean() && cycles < 110000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.frameId.expect(73.U)
      dut.io.info.bits.symbolCount.expect(256.U)
      dut.io.info.bits.nodeCount.expect(299.U)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
      dut.io.info.ready.poke(false.B)

      val nodes = ArrayBuffer.empty[Node]
      dut.io.node.ready.poke(true.B)
      while (nodes.size < 299 && cycles < 120000) {
        if (dut.io.node.valid.peekBoolean()) {
          val position = nodes.size
          dut.io.node.bits.index.expect(position.U)
          dut.io.node.bits.frameStart.expect((position == 0).B)
          dut.io.node.bits.frameEnd.expect((position == 298).B)
          nodes += Node(
            dut.io.node.bits.terminal.peekBoolean(),
            dut.io.node.bits.left.peek().litValue.toInt,
            dut.io.node.bits.right.peek().litValue.toInt,
            dut.io.node.bits.symbol.peek().litValue.toInt)
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(nodes.size == 299)
      assert(nodes.count(_.terminal) == 150)
      assert(nodes.filter(_.terminal).map(_.symbol).toSet == (0 until 150).toSet)
      nodes.zipWithIndex.foreach { case (node, position) =>
        if (node.terminal) {
          assert(node.left == 0 && node.right == 0)
        } else {
          assert(node.symbol == 0)
          assert(node.left > position)
          assert(node.right > position)
          assert(node.left != node.right)
        }
      }
      dut.io.node.ready.poke(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
