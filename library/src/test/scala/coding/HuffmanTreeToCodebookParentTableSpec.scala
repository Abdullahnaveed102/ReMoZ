/*
 * ReMoZ | coding | HuffmanTreeToCodebookParentTableSpec
 *
 * - Build a full parent table and hold an exact balanced codebook.
 * - Preserve uneven and one-symbol code orientation across reuse.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Locks exact codes, deterministic table-build latency, stalls, and recovery. */
class HuffmanTreeToCodebookParentTableSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HuffmanTreeToCodebookParentTable"

  private case class Node(
      terminal: Boolean,
      symbol: Int = 0,
      left: Option[Int] = None,
      right: Option[Int] = None
  )

  private def initialize(dut: HuffmanTreeToCodebookParentTable): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def pokeTree(
      dut: HuffmanTreeToCodebookParentTable,
      frameId: Int,
      symbolCount: Int,
      nodes: Seq[Node]
  ): Unit = {
    val maxNodes = 2 * dut.maxCodeEntries - 1
    dut.io.in.bits.frameId.poke(frameId.U)
    dut.io.in.bits.symbolCount.poke(symbolCount.U)
    dut.io.in.bits.symbolOffset.poke(
      nodes.filter(_.terminal).map(_.symbol).min.U)
    dut.io.in.bits.stateNum.poke(2.U)
    dut.io.in.bits.nodeCount.poke(nodes.size.U)
    dut.io.in.bits.rootIndex.poke((nodes.size - 1).U)
    for (index <- 0 until maxNodes) {
      val node = nodes.lift(index).getOrElse(Node(false))
      dut.io.in.bits.nodes(index).terminal.poke(node.terminal.B)
      dut.io.in.bits.nodes(index).symbol.poke(node.symbol.U)
      dut.io.in.bits.nodes(index).leftValid.poke(node.left.nonEmpty.B)
      dut.io.in.bits.nodes(index).leftIndex.poke(node.left.getOrElse(0).U)
      dut.io.in.bits.nodes(index).rightValid.poke(node.right.nonEmpty.B)
      dut.io.in.bits.nodes(index).rightIndex.poke(node.right.getOrElse(0).U)
    }
  }

  private def sendTree(dut: HuffmanTreeToCodebookParentTable): Unit = {
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.io.error.valid.expect(false.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForOutput(
      dut: HuffmanTreeToCodebookParentTable,
      limit: Int = 300
  ): Int = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit)
    cycles
  }

  it should "build a full parent table and hold an exact balanced codebook" in {
    test(new HuffmanTreeToCodebookParentTable(16, 64, 8, 8)) { dut =>
      initialize(dut)
      val leaves = Seq.tabulate(8)(index => Node(true, 1000 + index))
      val nodes = leaves ++ Seq(
        Node(false, left = Some(0), right = Some(1)),
        Node(false, left = Some(2), right = Some(3)),
        Node(false, left = Some(4), right = Some(5)),
        Node(false, left = Some(6), right = Some(7)),
        Node(false, left = Some(8), right = Some(9)),
        Node(false, left = Some(10), right = Some(11)),
        Node(false, left = Some(12), right = Some(13))
      )
      pokeTree(dut, frameId = 41, symbolCount = 32, nodes)
      sendTree(dut)
      val cycles = waitForOutput(dut)
      assert(cycles == 61)

      for (_ <- 0 until 4) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.frameId.expect(41.U)
        dut.io.out.bits.symbolCount.expect(32.U)
        dut.io.out.bits.entryCount.expect(8.U)
        for (index <- 0 until 8) {
          dut.io.out.bits.entries(index).symbol.expect((1000 + index).U)
          dut.io.out.bits.entries(index).code.expect(index.U)
          dut.io.out.bits.entries(index).bitLength.expect(3.U)
        }
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "preserve uneven and one-symbol code orientation across reuse" in {
    test(new HuffmanTreeToCodebookParentTable(16, 32, 4, 4)) { dut =>
      initialize(dut)
      val uneven = Seq(
        Node(true, 2),
        Node(true, 7),
        Node(true, 9),
        Node(false, left = Some(0), right = Some(1)),
        Node(false, left = Some(2), right = Some(3))
      )
      pokeTree(dut, frameId = 42, symbolCount = 7, uneven)
      sendTree(dut)
      assert(waitForOutput(dut) == 17)
      val expected = Seq((2, 2, 2), (7, 3, 2), (9, 0, 1))
      expected.zipWithIndex.foreach { case ((symbol, code, length), index) =>
        dut.io.out.bits.entries(index).symbol.expect(symbol.U)
        dut.io.out.bits.entries(index).code.expect(code.U)
        dut.io.out.bits.entries(index).bitLength.expect(length.U)
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      pokeTree(dut, frameId = 43, symbolCount = 5, Seq(Node(true, 65535)))
      sendTree(dut)
      assert(waitForOutput(dut) == 2)
      dut.io.out.bits.entryCount.expect(1.U)
      dut.io.out.bits.entries(0).symbol.expect(65535.U)
      dut.io.out.bits.entries(0).code.expect(0.U)
      dut.io.out.bits.entries(0).bitLength.expect(1.U)
    }
  }

  it should "reject malformed input immediately and recover on the next tree" in {
    test(new HuffmanTreeToCodebookParentTable(16, 16, 2, 2)) { dut =>
      initialize(dut)
      dut.io.out.ready.poke(true.B)
      val clean = Seq(
        Node(true, 5),
        Node(true, 8),
        Node(false, left = Some(0), right = Some(1))
      )
      pokeTree(dut, frameId = 44, symbolCount = 2, clean)
      dut.io.in.bits.nodes(2).leftValid.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      pokeTree(dut, frameId = 45, symbolCount = 2, clean)
      sendTree(dut)
      waitForOutput(dut)
      dut.io.out.bits.frameId.expect(45.U)
      dut.io.out.bits.entries(0).code.expect(0.U)
      dut.io.out.bits.entries(1).code.expect(1.U)
    }
  }
  it should "reject an over-depth tree without truncation and recover" in {
    test(new HuffmanTreeToCodebookParentTable(16, 32, 4, 1)) { dut =>
      initialize(dut)
      dut.io.out.ready.poke(true.B)
      val overDepth = Seq(
        Node(true, 2),
        Node(true, 7),
        Node(true, 9),
        Node(false, left = Some(0), right = Some(1)),
        Node(false, left = Some(2), right = Some(3))
      )
      pokeTree(dut, frameId = 46, symbolCount = 7, overDepth)
      sendTree(dut)
      var cycles = 0
      while (!dut.io.error.valid.peek().litToBoolean && cycles < 100) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      val clean = Seq(
        Node(true, 5),
        Node(true, 8),
        Node(false, left = Some(0), right = Some(1))
      )
      pokeTree(dut, frameId = 47, symbolCount = 2, clean)
      sendTree(dut)
      waitForOutput(dut)
      dut.io.out.bits.frameId.expect(47.U)
    }
  }
}
