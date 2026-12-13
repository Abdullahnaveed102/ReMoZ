/*
 * ReMoZ | coding | BoundedSparseHuffmanTreeBuilderIterativeSpec
 *
 * - Preserve the baseline distant-symbol topology under stalls.
 * - Preserve stable creation order for equal-frequency leaves.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random


private final case class ExpectedNode(
    frequency: Int,
    terminal: Boolean,
    symbol: Int,
    left: Option[Int] = None,
    right: Option[Int] = None
)
/**
  * Checks exact topology, tie ordering, stalls, capacity, and error recovery
  * for the iterative sparse Huffman timing candidate.
  */
class BoundedSparseHuffmanTreeBuilderIterativeSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedSparseHuffmanTreeBuilderIterative"

  /** Independent stable two-minimum software model. */
  private def buildExpected(
      entries: Seq[(Int, Int)]
  ): Seq[ExpectedNode] = {
    val nodes = ArrayBuffer.from(entries.map { case (symbol, frequency) =>
      ExpectedNode(frequency, terminal = true, symbol)
    })
    val live = scala.collection.mutable.Set.from(nodes.indices)

    while (live.size > 1) {
      val selected = live.toSeq
        .sortBy(index => (nodes(index).frequency, index))
        .take(2)
      val left = selected(0)
      val right = selected(1)
      live -= left
      live -= right
      val parentIndex = nodes.size
      nodes += ExpectedNode(
        nodes(left).frequency + nodes(right).frequency,
        terminal = false,
        symbol = 0,
        left = Some(left),
        right = Some(right)
      )
      live += parentIndex
    }
    nodes.toSeq
  }

  private def pokeRecord(
      dut: BoundedSparseHuffmanTreeBuilderIterative,
      frameId: Int,
      entries: Seq[(Int, Int)],
      maxEntries: Int
  ): Unit = {
    dut.io.in.bits.frameId.poke(frameId.U)
    dut.io.in.bits.symbolCount.poke(entries.map(_._2).sum.U)
    dut.io.in.bits.entryCount.poke(entries.size.U)
    for (index <- 0 until maxEntries) {
      val (symbol, frequency) =
        if (index < entries.size) entries(index) else (0, 0)
      dut.io.in.bits.entries(index).symbol.poke(symbol.U)
      dut.io.in.bits.entries(index).frequency.poke(frequency.U)
    }
  }

  private def sendRecord(
      dut: BoundedSparseHuffmanTreeBuilderIterative,
      frameId: Int,
      entries: Seq[(Int, Int)],
      maxEntries: Int
  ): Unit = {
    pokeRecord(dut, frameId, entries, maxEntries)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.io.error.valid.expect(false.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForOutput(
      dut: BoundedSparseHuffmanTreeBuilderIterative,
      maximumCycles: Int = 1200
  ): Int = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < maximumCycles) {
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < maximumCycles, "iterative tree build timed out")
    cycles
  }

  private def expectedBuildCycles(
      entryCount: Int,
      scanWidth: Int = 1
  ): Int = {
    val scanCycles =
      (entryCount until (2 * entryCount - 1))
        .map(nodeCount => (nodeCount + scanWidth - 1) / scanWidth)
        .sum
    entryCount + scanCycles + (entryCount - 1)
  }

  private def verifyTree(
      dut: BoundedSparseHuffmanTreeBuilderIterative,
      frameId: Int,
      entries: Seq[(Int, Int)],
      maxEntries: Int
  ): Unit = {
    val expected = buildExpected(entries)
    val maxNodes = 2 * maxEntries - 1

    dut.io.out.bits.frameId.expect(frameId.U)
    dut.io.out.bits.symbolCount.expect(entries.map(_._2).sum.U)
    dut.io.out.bits.symbolOffset.expect(entries.head._1.U)
    dut.io.out.bits.stateNum.expect(
      (entries.last._1 - entries.head._1 + 2).U
    )
    dut.io.out.bits.nodeCount.expect(expected.size.U)
    dut.io.out.bits.rootIndex.expect((expected.size - 1).U)

    for (index <- 0 until maxNodes) {
      val node = dut.io.out.bits.nodes(index)
      if (index < expected.size) {
        val reference = expected(index)
        node.terminal.expect(reference.terminal.B)
        node.symbol.expect(reference.symbol.U)
        node.leftValid.expect(reference.left.nonEmpty.B)
        node.leftIndex.expect(reference.left.getOrElse(0).U)
        node.rightValid.expect(reference.right.nonEmpty.B)
        node.rightIndex.expect(reference.right.getOrElse(0).U)
      } else {
        node.terminal.expect(false.B)
        node.symbol.expect(0.U)
        node.leftValid.expect(false.B)
        node.leftIndex.expect(0.U)
        node.rightValid.expect(false.B)
        node.rightIndex.expect(0.U)
      }
    }
  }

  it should "preserve the baseline distant-symbol topology under stalls" in {
    test(new BoundedSparseHuffmanTreeBuilderIterative(16, 8, 3)) { dut =>
      val entries = Seq((0, 1), (32768, 2), (65535, 1))
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      sendRecord(dut, frameId = 9, entries, maxEntries = 3)
      waitForOutput(dut)

      for (_ <- 0 until 4) {
        verifyTree(dut, frameId = 9, entries, maxEntries = 3)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "preserve stable creation order for equal-frequency leaves" in {
    test(new BoundedSparseHuffmanTreeBuilderIterative(16, 64, 8)) { dut =>
      val entries = Seq.tabulate(8)(index => (index * 8191, 1))
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      sendRecord(dut, frameId = 10, entries, maxEntries = 8)
      val cycles = waitForOutput(dut)
      assert(cycles == expectedBuildCycles(entries.size))
      verifyTree(dut, frameId = 10, entries, maxEntries = 8)

      val expectedChildren =
        Seq((0, 1), (2, 3), (4, 5), (6, 7), (8, 9), (10, 11), (12, 13))
      expectedChildren.zipWithIndex.foreach { case ((left, right), lane) =>
        val node = dut.io.out.bits.nodes(8 + lane)
        node.leftIndex.expect(left.U)
        node.rightIndex.expect(right.U)
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "match an independent model at full capacity across frames" in {
    test(new BoundedSparseHuffmanTreeBuilderIterative(16, 64, 16)) { dut =>
      val random = new Random(0x48554646)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      for (frame <- 0 until 20) {
        val entryCount = if (frame == 0) 16 else 1 + random.nextInt(16)
        val symbols = scala.collection.mutable.Set.empty[Int]
        while (symbols.size < entryCount) {
          symbols += random.nextInt(65536)
        }
        val entries = symbols.toSeq.sorted.map { symbol =>
          (symbol, 1 + random.nextInt(4))
        }

        sendRecord(dut, frameId = 100 + frame, entries, maxEntries = 16)
        val buildCycles = waitForOutput(dut)
        assert(
          buildCycles == expectedBuildCycles(entries.size),
          s"unexpected build latency for ${entries.size} entries"
        )
        verifyTree(dut, frameId = 100 + frame, entries, maxEntries = 16)

        // Exercise output retention independently of the long internal build.
        val stallCycles = random.nextInt(5)
        for (_ <- 0 until stallCycles) {
          verifyTree(dut, frameId = 100 + frame, entries, maxEntries = 16)
          dut.clock.step()
        }
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }

  it should "preserve exact trees and reduce cycles across grouped scan widths" in {
    Seq(2, 4, 8, 16).foreach { scanWidth =>
      test(new BoundedSparseHuffmanTreeBuilderIterative(
        symbolBits = 16,
        maxFrameSymbols = 64,
        maxCodeEntries = 16,
        scanWidth = scanWidth
      )) { dut =>
        val entries = Seq.tabulate(16) { index =>
          // Repeated frequencies exercise the creation-index tie rule across
          // group boundaries, including the partial final scan group.
          (index * 4095, 1 + (index % 4))
        }
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)

        sendRecord(dut, 200 + scanWidth, entries, maxEntries = 16)
        val cycles = waitForOutput(dut)
        assert(cycles == expectedBuildCycles(entries.size, scanWidth))
        verifyTree(
          dut,
          frameId = 200 + scanWidth,
          entries,
          maxEntries = 16
        )

        // Grouping is internal only; the exact result must remain stable
        // under downstream backpressure just like the scalar baseline.
        dut.clock.step(3)
        verifyTree(
          dut,
          frameId = 200 + scanWidth,
          entries,
          maxEntries = 16
        )
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
      }
    }
  }

  it should "feed the exact tree into reusable codebook conversion" in {
    test(new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      16, 64, 8, 8
    )) { dut =>
      // The iterative build and serialized codebook walk are intentionally
      // multi-cycle; keep a finite watchdog above their combined bound.
      dut.clock.setTimeout(2000)
      val entries = Seq.tabulate(8)(index => (index * 1000, 1))
      dut.io.in.valid.poke(false.B)
      dut.io.tree.ready.poke(true.B)
      dut.io.codebook.ready.poke(false.B)

      dut.io.in.bits.frameId.poke(30.U)
      dut.io.in.bits.symbolCount.poke(8.U)
      dut.io.in.bits.entryCount.poke(8.U)
      entries.zipWithIndex.foreach { case ((symbol, frequency), index) =>
        dut.io.in.bits.entries(index).symbol.poke(symbol.U)
        dut.io.in.bits.entries(index).frequency.poke(frequency.U)
      }
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var sawTree = false
      var cycles = 0
      while ((!sawTree || !dut.io.codebook.valid.peek().litToBoolean) &&
          cycles < 1200) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.tree.valid.peek().litToBoolean) {
          dut.io.tree.bits.frameId.expect(30.U)
          dut.io.tree.bits.nodeCount.expect(15.U)
          dut.io.tree.bits.rootIndex.expect(14.U)
          entries.zipWithIndex.foreach { case ((symbol, _), index) =>
            dut.io.tree.bits.nodes(index).terminal.expect(true.B)
            dut.io.tree.bits.nodes(index).symbol.expect(symbol.U)
          }
          sawTree = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawTree)
      assert(cycles < 1200)

      for (_ <- 0 until 3) {
        dut.io.codebook.valid.expect(true.B)
        dut.io.codebook.bits.frameId.expect(30.U)
        dut.io.codebook.bits.symbolCount.expect(8.U)
        dut.io.codebook.bits.entryCount.expect(8.U)
        entries.zipWithIndex.foreach { case ((symbol, _), index) =>
          dut.io.codebook.bits.entries(index).symbol.expect(symbol.U)
          dut.io.codebook.bits.entries(index).code.expect(index.U)
          dut.io.codebook.bits.entries(index).bitLength.expect(3.U)
        }
        dut.clock.step()
      }
      dut.io.codebook.ready.poke(true.B)
      dut.clock.step()
    }
  }
  it should "atomically fork a stalled tree into the parent-table converter" in {
    test(new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      symbolBits = 16,
      maxFrameSymbols = 64,
      maxCodeEntries = 4,
      maxCodeBits = 8,
      useParentTableConverter = true,
      scanWidth = 4
    )) { dut =>
      dut.clock.setTimeout(1000)
      val entries = Seq((0, 1), (21845, 1), (43690, 1), (65535, 1))

      dut.io.in.valid.poke(false.B)
      dut.io.tree.ready.poke(false.B)
      dut.io.codebook.ready.poke(false.B)
      dut.io.in.bits.frameId.poke(31.U)
      dut.io.in.bits.symbolCount.poke(4.U)
      dut.io.in.bits.entryCount.poke(4.U)
      entries.zipWithIndex.foreach { case ((symbol, frequency), index) =>
        dut.io.in.bits.entries(index).symbol.poke(symbol.U)
        dut.io.in.bits.entries(index).frequency.poke(frequency.U)
      }

      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.tree.valid.peek().litToBoolean && cycles < 500) {
        dut.io.error.valid.expect(false.B)
        dut.io.codebook.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 500, "parent-table wrapper tree timed out")

      // The public tree and the converter input are one atomic fork. With the
      // public branch stalled, neither branch may consume the record.
      for (_ <- 0 until 4) {
        dut.io.tree.valid.expect(true.B)
        dut.io.tree.bits.frameId.expect(31.U)
        dut.io.tree.bits.symbolCount.expect(4.U)
        dut.io.tree.bits.nodeCount.expect(7.U)
        dut.io.tree.bits.rootIndex.expect(6.U)
        entries.zipWithIndex.foreach { case ((symbol, _), index) =>
          dut.io.tree.bits.nodes(index).terminal.expect(true.B)
          dut.io.tree.bits.nodes(index).symbol.expect(symbol.U)
        }
        dut.io.codebook.valid.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.tree.ready.poke(true.B)
      dut.io.tree.valid.expect(true.B)
      dut.clock.step()
      dut.io.tree.ready.poke(false.B)

      cycles = 0
      while (!dut.io.codebook.valid.peek().litToBoolean && cycles < 300) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 300, "parent-table wrapper codebook timed out")

      // Equal-frequency leaves use stable creation order, yielding the exact
      // balanced two-bit codebook below. The result must remain stable while
      // its consumer is stalled.
      for (_ <- 0 until 4) {
        dut.io.codebook.valid.expect(true.B)
        dut.io.codebook.bits.frameId.expect(31.U)
        dut.io.codebook.bits.symbolCount.expect(4.U)
        dut.io.codebook.bits.entryCount.expect(4.U)
        entries.zipWithIndex.foreach { case ((symbol, _), index) =>
          dut.io.codebook.bits.entries(index).symbol.expect(symbol.U)
          dut.io.codebook.bits.entries(index).code.expect(index.U)
          dut.io.codebook.bits.entries(index).bitLength.expect(2.U)
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.codebook.ready.poke(true.B)
      dut.clock.step()
      dut.io.codebook.valid.expect(false.B)
    }
  }

  it should "report late parent-table depth failure and recover cleanly" in {
    test(new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      symbolBits = 16,
      maxFrameSymbols = 32,
      maxCodeEntries = 4,
      maxCodeBits = 1,
      useParentTableConverter = true
    )) { dut =>
      dut.clock.setTimeout(1000)
      dut.io.in.valid.poke(false.B)
      dut.io.tree.ready.poke(true.B)
      dut.io.codebook.ready.poke(true.B)

      def send(frameId: Int, entries: Seq[(Int, Int)]): Unit = {
        dut.io.in.bits.frameId.poke(frameId.U)
        dut.io.in.bits.symbolCount.poke(entries.map(_._2).sum.U)
        dut.io.in.bits.entryCount.poke(entries.size.U)
        for (index <- 0 until 4) {
          val (symbol, frequency) = entries.lift(index).getOrElse((0, 0))
          dut.io.in.bits.entries(index).symbol.poke(symbol.U)
          dut.io.in.bits.entries(index).frequency.poke(frequency.U)
        }
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      // Three equal leaves necessarily put two leaves at depth two, beyond
      // this instance's one-bit capacity. The public tree has already been
      // accepted when the converter discovers that late failure.
      send(frameId = 32, Seq((0, 1), (32768, 1), (65535, 1)))
      var sawTree = false
      var cycles = 0
      while (!dut.io.error.valid.peek().litToBoolean && cycles < 500) {
        dut.io.codebook.valid.expect(false.B)
        if (dut.io.tree.valid.peek().litToBoolean) {
          dut.io.tree.bits.frameId.expect(32.U)
          dut.io.tree.bits.nodeCount.expect(5.U)
          sawTree = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawTree, "public tree was not emitted before late depth failure")
      assert(cycles < 500, "late parent-table depth failure timed out")
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.io.codebook.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)

      send(frameId = 33, Seq((65535, 5)))
      var sawRecoveryTree = false
      cycles = 0
      while (!dut.io.codebook.valid.peek().litToBoolean && cycles < 300) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.tree.valid.peek().litToBoolean) {
          dut.io.tree.bits.frameId.expect(33.U)
          dut.io.tree.bits.nodeCount.expect(1.U)
          sawRecoveryTree = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawRecoveryTree)
      assert(cycles < 300, "one-symbol recovery codebook timed out")
      dut.io.codebook.bits.frameId.expect(33.U)
      dut.io.codebook.bits.symbolCount.expect(5.U)
      dut.io.codebook.bits.entryCount.expect(1.U)
      dut.io.codebook.bits.entries(0).symbol.expect(65535.U)
      dut.io.codebook.bits.entries(0).code.expect(0.U)
      dut.io.codebook.bits.entries(0).bitLength.expect(1.U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
    }
  }
  it should "reject malformed input and accept the next valid frame" in {
    test(new BoundedSparseHuffmanTreeBuilderIterative(16, 8, 3)) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.valid.poke(false.B)

      val malformed = Seq((32768, 1), (0, 1))
      pokeRecord(dut, frameId = 20, malformed, maxEntries = 3)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      val valid = Seq((5, 3))
      sendRecord(dut, frameId = 21, valid, maxEntries = 3)
      waitForOutput(dut)
      verifyTree(dut, frameId = 21, valid, maxEntries = 3)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
