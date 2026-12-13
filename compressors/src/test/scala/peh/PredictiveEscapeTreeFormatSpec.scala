/*
 * ReMoZ | peh | PredictiveEscapeTreeFormatSpec
 *
 * - Serialize exactly one tag byte per node and one byte per leaf.
 * - Parse the exact bytes into validated seven-bit decoder nodes.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact seven-bit tree bytes, inverse nodes, padding checks, and recovery. */
class PredictiveEscapeTreeFormatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the PEH1 compact preorder tree boundary"

  private val MaxFrame = 32
  private val MaxEntries = 4
  private val expectedBytes = Seq(0, 0, 1, 0, 1, 2, 1, 127)

  private case class Node(
      terminal: Boolean,
      left: Int,
      right: Int,
      symbol: Int
  )

  private val expectedNodes = Seq(
    Node(terminal = false, 1, 4, 0),
    Node(terminal = false, 2, 3, 0),
    Node(terminal = true, 0, 0, 0),
    Node(terminal = true, 0, 0, 2),
    Node(terminal = true, 0, 0, 127)
  )

  private def pokeTree(dut: PredictiveEscapeTreeSerializer): Unit = {
    dut.io.in.bits.frameId.poke(17.U)
    dut.io.in.bits.symbolCount.poke(8.U)
    dut.io.in.bits.symbolOffset.poke(0.U)
    dut.io.in.bits.stateNum.poke(128.U)
    dut.io.in.bits.nodeCount.poke(5.U)
    dut.io.in.bits.rootIndex.poke(4.U)
    for (index <- 0 until 7) {
      val activeLeaf = index < 3
      val activeInternal = index == 3 || index == 4
      val symbol = index match {
        case 0 => 0
        case 1 => 2
        case 2 => 127
        case _ => 0
      }
      dut.io.in.bits.nodes(index).terminal.poke(activeLeaf.B)
      dut.io.in.bits.nodes(index).symbol.poke(symbol.U)
      dut.io.in.bits.nodes(index).leftValid.poke(activeInternal.B)
      dut.io.in.bits.nodes(index).rightValid.poke(activeInternal.B)
      dut.io.in.bits.nodes(index).leftIndex.poke(
        (if (index == 3) 0 else if (index == 4) 3 else 0).U)
      dut.io.in.bits.nodes(index).rightIndex.poke(
        (if (index == 3) 1 else if (index == 4) 2 else 0).U)
    }
  }

  private def configure(
      dut: PredictiveEscapeTreeParser,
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
      dut: PredictiveEscapeTreeParser,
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

  it should "serialize exactly one tag byte per node and one byte per leaf" in {
    test(new PredictiveEscapeTreeSerializer(
      maxFrameSymbols = MaxFrame,
      maxCodeEntries = MaxEntries
    )) { dut =>
      val random = new Random(0x504548)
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
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == expectedBytes.size - 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.toSeq == expectedBytes)
    }
  }

  it should "parse the exact bytes into validated seven-bit decoder nodes" in {
    test(new PredictiveEscapeTreeParser(
      maxFrameSymbols = MaxFrame,
      maxCodeEntries = MaxEntries,
      maxCodeBits = 3
    )) { dut =>
      val random = new Random(0x7ee)
      val observed = ArrayBuffer.empty[Node]
      var sawInfo = false
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.info.ready.poke(false.B)
      dut.io.node.ready.poke(false.B)
      configure(dut, frameId = 23, leaves = 3, bytes = expectedBytes.size)
      drive(dut, expectedBytes)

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

  it should "reject a nonzero padding bit and recover on a valid tree" in {
    test(new PredictiveEscapeTreeParser(
      maxFrameSymbols = MaxFrame,
      maxCodeEntries = MaxEntries,
      maxCodeBits = 3
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.info.ready.poke(true.B)
      dut.io.node.ready.poke(true.B)

      configure(dut, frameId = 31, leaves = 1, bytes = 2)
      drive(dut, Seq(1, 0x80))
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

      configure(dut, frameId = 32, leaves = 1, bytes = 2)
      drive(dut, Seq(1, 127))
      var sawInfo = false
      var sawNode = false
      cycles = 0
      while ((!sawInfo || !sawNode) && cycles < 200) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.info.valid.peek().litToBoolean) {
          dut.io.info.bits.frameId.expect(32.U)
          sawInfo = true
        }
        if (dut.io.node.valid.peek().litToBoolean) {
          dut.io.node.bits.terminal.expect(true.B)
          dut.io.node.bits.symbol.expect(127.U)
          sawNode = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawInfo && sawNode)
    }
  }
}
