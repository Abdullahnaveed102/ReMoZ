/*
 * ReMoZ | sz3 | Sz3StreamingHuffmanTreeParserSpec
 *
 * - Publish the exact validated preorder stream under stalls.
 * - Reject duplicate leaves and recover for a clean tree.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies exact streamed nodes, iterative validation, stalls, and recovery. */
class Sz3StreamingHuffmanTreeParserSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3StreamingHuffmanTreeParser"

  private val MaxFrame = 16
  private val MaxEntries = 4
  private val MaxNodes = 2 * MaxEntries - 1

  private case class ExpectedNode(
      terminal: Boolean,
      left: Int,
      right: Int,
      symbol: Int
  )

  private val expectedNodes = Seq(
    ExpectedNode(terminal = false, 1, 2, 0),
    ExpectedNode(terminal = true, 0, 0, 3),
    ExpectedNode(terminal = false, 3, 4, 0),
    ExpectedNode(terminal = true, 0, 0, 5),
    ExpectedNode(terminal = false, 5, 6, 0),
    ExpectedNode(terminal = true, 0, 0, 9),
    ExpectedNode(terminal = true, 0, 0, 12)
  )

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  private def treeBytes(
      values: Seq[Int] = Seq(0, 0, 0, 2, 0, 6, 9),
      left: Seq[Int] = Seq(1, 0, 3, 0, 5, 0, 0),
      right: Seq[Int] = Seq(2, 0, 4, 0, 6, 0, 0)
  ): Seq[Int] =
    le(3, 4) ++
      Seq(0, 0, 0, MaxNodes) ++
      Seq(0, 0, 0, 8) ++
      Seq(0) ++
      left ++ right ++
      values.flatMap(value => le(value, 4)) ++
      Seq(0, 1, 0, 1, 0, 1, 1)

  private def initialize(
      dut: Sz3StreamingHuffmanTreeParser
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.info.ready.poke(false.B)
    dut.io.node.ready.poke(false.B)
  }

  private def configure(
      dut: Sz3StreamingHuffmanTreeParser,
      frameId: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(4.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def driveTree(
      dut: Sz3StreamingHuffmanTreeParser,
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

  it should "publish the exact validated preorder stream under stalls" in {
    test(new Sz3StreamingHuffmanTreeParser(
      MaxFrame,
      MaxEntries
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val random = new Random(0x535450)
      initialize(dut)
      configure(dut, 21)
      driveTree(dut, treeBytes())

      var sawInfo = false
      val observed = ArrayBuffer.empty[ExpectedNode]
      var cycles = 0
      while ((!sawInfo || observed.size < expectedNodes.size) &&
          cycles < 5000) {
        val infoReady = random.nextBoolean()
        val nodeReady = random.nextBoolean()
        dut.io.info.ready.poke(infoReady.B)
        dut.io.node.ready.poke(nodeReady.B)
        dut.io.error.valid.expect(false.B)

        if (dut.io.info.valid.peek().litToBoolean && infoReady) {
          dut.io.info.bits.frameId.expect(21.U)
          dut.io.info.bits.symbolCount.expect(4.U)
          dut.io.info.bits.nodeCount.expect(MaxNodes.U)
          sawInfo = true
        }
        if (dut.io.node.valid.peek().litToBoolean && nodeReady) {
          val index = observed.size
          dut.io.node.bits.index.expect(index.U)
          dut.io.node.bits.frameStart.expect((index == 0).B)
          dut.io.node.bits.frameEnd.expect(
            (index == expectedNodes.size - 1).B
          )
          observed += ExpectedNode(
            dut.io.node.bits.terminal.peek().litToBoolean,
            dut.io.node.bits.left.peek().litValue.toInt,
            dut.io.node.bits.right.peek().litValue.toInt,
            dut.io.node.bits.symbol.peek().litValue.toInt
          )
        }
        dut.clock.step()
        cycles += 1
      }

      assert(cycles < 5000)
      assert(sawInfo)
      assert(observed.toSeq == expectedNodes)
    }
  }

  it should "reject duplicate leaves and recover for a clean tree" in {
    test(new Sz3StreamingHuffmanTreeParser(
      MaxFrame,
      MaxEntries
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.io.info.ready.poke(true.B)
      dut.io.node.ready.poke(true.B)

      configure(dut, 31)
      driveTree(dut, treeBytes(
        values = Seq(0, 0, 0, 2, 0, 6, 6)
      ))

      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 5000) {
        dut.io.info.valid.expect(false.B)
        dut.io.node.valid.expect(false.B)
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          sawError = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)

      configure(dut, 32)
      driveTree(dut, treeBytes())

      var recoveredInfo = false
      val recovered = ArrayBuffer.empty[Int]
      cycles = 0
      while ((!recoveredInfo || recovered.size < MaxNodes) &&
          cycles < 5000) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.info.valid.peek().litToBoolean) {
          dut.io.info.bits.frameId.expect(32.U)
          recoveredInfo = true
        }
        if (dut.io.node.valid.peek().litToBoolean) {
          recovered += dut.io.node.bits.symbol.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }

      assert(cycles < 5000)
      assert(recoveredInfo)
      assert(recovered.toSeq == expectedNodes.map(_.symbol))
    }
  }

  it should "reject a node without exactly one parent" in {
    test(new Sz3StreamingHuffmanTreeParser(
      MaxFrame,
      MaxEntries
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.io.info.ready.poke(true.B)
      dut.io.node.ready.poke(true.B)
      configure(dut, 41)
      driveTree(dut, treeBytes(
        right = Seq(3, 0, 4, 0, 6, 0, 0)
      ))

      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 5000) {
        dut.io.info.valid.expect(false.B)
        dut.io.node.valid.expect(false.B)
        if (dut.io.error.valid.peek().litToBoolean) sawError = true
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)
    }
  }
}

