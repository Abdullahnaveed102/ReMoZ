/*
 * ReMoZ | boh | BlockOffsetHuffmanTreeFormatSpec
 *
 * - Serialize the exact compact preorder byte sequence under stalls.
 * - Parse the exact bytes into forward-linked generic decoder nodes.
 */

package modularhwcomp.formats.blockoffsethuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Locks BOH1 preorder bytes, inverse nodes, depth, uniqueness, and recovery. */
class BlockOffsetHuffmanTreeFormatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the BOH1 compact Huffman tree boundary"

  private val MaxFrame = 32
  private val MaxEntries = 4
  private val expectedBytes = Seq(
    0, 0,
    1, 3, 0,
    1, 5, 0,
    1, 9, 0
  )

  private case class Node(
      terminal: Boolean,
      left: Int,
      right: Int,
      symbol: Int
  )

  private val expectedNodes = Seq(
    Node(terminal = false, 1, 4, 0),
    Node(terminal = false, 2, 3, 0),
    Node(terminal = true, 0, 0, 3),
    Node(terminal = true, 0, 0, 5),
    Node(terminal = true, 0, 0, 9)
  )

  private def pokeTree(
      dut: BlockOffsetHuffmanTreeSerializer,
      duplicate: Boolean = false
  ): Unit = {
    dut.io.in.bits.frameId.poke(17.U)
    dut.io.in.bits.symbolCount.poke(8.U)
    dut.io.in.bits.symbolOffset.poke(3.U)
    dut.io.in.bits.stateNum.poke(7.U)
    dut.io.in.bits.nodeCount.poke(5.U)
    dut.io.in.bits.rootIndex.poke(4.U)
    for (index <- 0 until 7) {
      val activeLeaf = index < 3
      val activeInternal = index == 3 || index == 4
      val symbol = index match {
        case 0 => 3
        case 1 => if (duplicate) 3 else 5
        case 2 => 9
        case _ => 0
      }
      dut.io.in.bits.nodes(index).terminal.poke(activeLeaf.B)
      dut.io.in.bits.nodes(index).symbol.poke(symbol.U)
      dut.io.in.bits.nodes(index).leftValid.poke(activeInternal.B)
      dut.io.in.bits.nodes(index).rightValid.poke(activeInternal.B)
      dut.io.in.bits.nodes(index).leftIndex.poke(
        (if (index == 3) 0 else if (index == 4) 3 else 0).U
      )
      dut.io.in.bits.nodes(index).rightIndex.poke(
        (if (index == 3) 1 else if (index == 4) 2 else 0).U
      )
    }
  }

  private def configure(
      dut: BlockOffsetHuffmanTreeParser,
      frameId: Int,
      leaves: Int,
      bytes: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(8.U)
    dut.io.cfg.bits.leafCount.poke(leaves.U)
    dut.io.cfg.bits.treeBytes.poke(bytes.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def drive(
      dut: BlockOffsetHuffmanTreeParser,
      bytes: Seq[Int]
  ): Unit = {
    var index = 0
    var cycles = 0
    while (index < bytes.size && cycles < 5000) {
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke(bytes(index).U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
      val fire = dut.io.in.ready.peek().litToBoolean
      dut.clock.step()
      if (fire) index += 1
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(index == bytes.size)
  }

  it should "serialize the exact compact preorder byte sequence under stalls" in {
    test(new BlockOffsetHuffmanTreeSerializer(
      sampleBits = 16,
      maxFrameSymbols = MaxFrame,
      maxCodeEntries = MaxEntries
    )) { dut =>
      val random = new Random(0xb0f1)
      val observed = ArrayBuffer.empty[Int]
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      pokeTree(dut)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (observed.size < expectedBytes.size && cycles < 5000) {
        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == expectedBytes.size - 1).B
          )
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.toSeq == expectedBytes)
    }
  }

  it should "parse the exact bytes into forward-linked generic decoder nodes" in {
    test(new BlockOffsetHuffmanTreeParser(
      sampleBits = 16,
      maxFrameSymbols = MaxFrame,
      maxCodeEntries = MaxEntries
    )) { dut =>
      val random = new Random(0xdec0de)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.info.ready.poke(false.B)
      dut.io.node.ready.poke(false.B)
      configure(dut, 23, leaves = 3, bytes = expectedBytes.size)
      drive(dut, expectedBytes)

      var sawInfo = false
      val observed = ArrayBuffer.empty[Node]
      var cycles = 0
      while ((!sawInfo || observed.size < expectedNodes.size) && cycles < 5000) {
        val infoReady = random.nextBoolean()
        val nodeReady = random.nextBoolean()
        dut.io.info.ready.poke(infoReady.B)
        dut.io.node.ready.poke(nodeReady.B)
        dut.io.error.valid.expect(false.B)
        if (dut.io.info.valid.peek().litToBoolean && infoReady) {
          dut.io.info.bits.frameId.expect(23.U)
          dut.io.info.bits.symbolCount.expect(8.U)
          dut.io.info.bits.nodeCount.expect(5.U)
          sawInfo = true
        }
        if (dut.io.node.valid.peek().litToBoolean && nodeReady) {
          val index = observed.size
          dut.io.node.bits.index.expect(index.U)
          dut.io.node.bits.frameStart.expect((index == 0).B)
          dut.io.node.bits.frameEnd.expect((index == 4).B)
          observed += Node(
            dut.io.node.bits.terminal.peek().litToBoolean,
            dut.io.node.bits.left.peek().litValue.toInt,
            dut.io.node.bits.right.peek().litValue.toInt,
            dut.io.node.bits.symbol.peek().litValue.toInt
          )
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawInfo)
      assert(observed.toSeq == expectedNodes)
    }
  }

  it should "reject duplicate symbols and recover on the next configured tree" in {
    test(new BlockOffsetHuffmanTreeParser(
      sampleBits = 16,
      maxFrameSymbols = MaxFrame,
      maxCodeEntries = MaxEntries
    )) { dut =>
      val duplicate = Seq(0, 1, 3, 0, 1, 3, 0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.info.ready.poke(true.B)
      dut.io.node.ready.poke(true.B)
      configure(dut, 31, leaves = 2, bytes = duplicate.size)
      drive(dut, duplicate)

      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 100) {
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          sawError = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)

      configure(dut, 32, leaves = 3, bytes = expectedBytes.size)
      drive(dut, expectedBytes)
      cycles = 0
      while (!dut.io.info.valid.peek().litToBoolean && cycles < 500) {
        dut.clock.step()
        cycles += 1
      }
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.frameId.expect(32.U)
    }
  }

  it should "parse the one-leaf UInt32 boundary without inventing a child" in {
    test(new BlockOffsetHuffmanTreeParser(
      sampleBits = 32,
      maxFrameSymbols = MaxFrame,
      maxCodeEntries = MaxEntries
    )) { dut =>
      val oneLeaf = Seq(1, 0x78, 0x56, 0x34, 0x12)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.info.ready.poke(true.B)
      dut.io.node.ready.poke(true.B)
      configure(dut, 37, leaves = 1, bytes = oneLeaf.size)
      drive(dut, oneLeaf)

      var cycles = 0
      while (!dut.io.info.valid.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.nodeCount.expect(1.U)
      dut.clock.step()
      dut.io.node.valid.expect(true.B)
      dut.io.node.bits.terminal.expect(true.B)
      dut.io.node.bits.left.expect(0.U)
      dut.io.node.bits.right.expect(0.U)
      dut.io.node.bits.symbol.expect("h12345678".U)
      dut.io.node.bits.frameStart.expect(true.B)
      dut.io.node.bits.frameEnd.expect(true.B)
    }
  }

  it should "reject every unused bit for a narrow symbol in two bytes" in {
    test(new BlockOffsetHuffmanTreeParser(
      sampleBits = 16,
      maxFrameSymbols = MaxFrame,
      maxCodeEntries = MaxEntries,
      maxCodeBits = 3,
      symbolBits = 7
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.info.ready.poke(true.B)
      dut.io.node.ready.poke(true.B)

      def reject(frameId: Int, bytes: Seq[Int]): Unit = {
        configure(dut, frameId, leaves = 1, bytes = bytes.size)
        var index = 0
        var sawError = false
        var cycles = 0
        while (!sawError && cycles < 100) {
          dut.io.in.valid.poke((index < bytes.size).B)
          if (index < bytes.size) {
            dut.io.in.bits.data.poke(bytes(index).U)
            dut.io.in.bits.nBytes.poke(1.U)
            dut.io.in.bits.frameStart.poke((index == 0).B)
            dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
            val fire = dut.io.in.ready.peek().litToBoolean
            dut.clock.step()
            if (fire) index += 1
          } else {
            dut.clock.step()
          }
          sawError = dut.io.error.valid.peek().litToBoolean
          cycles += 1
        }
        assert(sawError)
        dut.io.in.valid.poke(false.B)
        dut.io.info.valid.expect(false.B)
        dut.io.node.valid.expect(false.B)
        dut.clock.step()
      }

      reject(frameId = 38, Seq(1, 0x80, 0x00))
      reject(frameId = 39, Seq(1, 0x7f, 0x01))

      val valid = Seq(1, 0x7f, 0x00)
      configure(dut, 40, leaves = 1, bytes = valid.size)
      drive(dut, valid)
      var cycles = 0
      while (!dut.io.info.valid.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      dut.io.info.valid.expect(true.B)
      dut.clock.step()
      dut.io.node.valid.expect(true.B)
      dut.io.node.bits.symbol.expect(127.U)
    }
  }

  it should "reject a tree deeper than the configured 32-bit code bound" in {
    test(new BlockOffsetHuffmanTreeParser(
      sampleBits = 16,
      maxFrameSymbols = MaxFrame,
      maxCodeEntries = MaxEntries,
      maxCodeBits = 2
    )) { dut =>
      val tooDeep = Seq(
        0, 0, 0,
        1, 1, 0,
        1, 2, 0,
        1, 3, 0,
        1, 4, 0
      )
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.info.ready.poke(true.B)
      dut.io.node.ready.poke(true.B)
      configure(dut, 41, leaves = 4, bytes = tooDeep.size)

      var index = 0
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 100) {
        dut.io.in.valid.poke((index < tooDeep.size).B)
        if (index < tooDeep.size) {
          dut.io.in.bits.data.poke(tooDeep(index).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == tooDeep.size - 1).B)
          if (dut.io.in.ready.peek().litToBoolean) index += 1
        }
        if (dut.io.error.valid.peek().litToBoolean) sawError = true
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)
      dut.io.info.valid.expect(false.B)
      dut.io.node.valid.expect(false.B)
    }
  }

  it should "reject duplicate leaves before a serializer emits any byte" in {
    test(new BlockOffsetHuffmanTreeSerializer(
      sampleBits = 16,
      maxFrameSymbols = MaxFrame,
      maxCodeEntries = MaxEntries
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      pokeTree(dut, duplicate = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 100) {
        dut.io.out.valid.expect(false.B)
        if (dut.io.error.valid.peek().litToBoolean) sawError = true
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)
    }
  }
}
