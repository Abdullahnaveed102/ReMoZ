/*
 * ReMoZ | coding | SparseHuffmanArtifactPhaseSchedulerSpec
 *
 * - Reuse one descriptor for entropy, preorder, and prefix phases.
 * - Drain an accepted entropy peer before exposing error and recover.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Random

class SparseHuffmanArtifactPhaseSchedulerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  private case class TreeNode(
      terminal: Boolean,
      symbol: Int = 0,
      left: Int = 0,
      right: Int = 0
  )

  behavior of "SparseHuffmanArtifactPhaseScheduler"

  it should "reuse one descriptor for entropy, preorder, and prefix phases" in {
    test(new SparseHuffmanArtifactPhaseScheduler(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxCodeEntries = 8,
      maxCodeBits = 7,
      metadataBits = 8,
      validateTreeTraversal = true,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.histogramRead.ready.poke(true.B)
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.treeRead.ready.poke(true.B)
      dut.io.treeIn.valid.poke(false.B)
      dut.io.entropy.ready.poke(false.B)
      dut.io.reuse.valid.poke(false.B)
      dut.io.tree.ready.poke(false.B)
      dut.io.symbols.valid.poke(false.B)
      dut.io.bits.ready.poke(false.B)
      dut.clock.step()

      val histogram = Vector((1, 2), (2, 1), (3, 1))
      val codebook = Vector((1, 0, 1), (2, 2, 2), (3, 3, 2))
      val nodes = Vector(
        TreeNode(terminal = true, symbol = 1),
        TreeNode(terminal = true, symbol = 2),
        TreeNode(terminal = true, symbol = 3),
        TreeNode(terminal = false, left = 0, right = 1),
        TreeNode(terminal = false, left = 3, right = 2)
      )
      val sourceSymbols = Vector(1, 2, 3, 1)
      val expectedPreorder = Vector(4, 3, 0, 1, 2)
      val expectedBits = Vector(0, 1, 0, 1, 1, 0)
      val random = new Random(0x5ced)

      dut.io.descriptor.bits.frameId.poke(9.U)
      dut.io.descriptor.bits.symbolCount.poke(4.U)
      dut.io.descriptor.bits.entryCount.poke(3.U)
      dut.io.descriptor.bits.symbolOffset.poke(1.U)
      dut.io.descriptor.bits.stateNum.poke(4.U)
      dut.io.descriptor.bits.nodeCount.poke(5.U)
      dut.io.descriptor.bits.rootIndex.poke(4.U)
      dut.io.descriptor.bits.metadata.poke(2.U)
      dut.io.descriptor.valid.poke(true.B)
      while (!dut.io.descriptor.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      var histogramPending: Option[Int] = None
      var codebookPending: Option[Int] = None
      var entropyBits: Option[Int] = None
      var cycles = 0
      while (entropyBits.isEmpty && cycles < 500) {
        dut.io.histogramIn.valid.poke(histogramPending.nonEmpty.B)
        histogramPending.foreach { index =>
          val (symbol, frequency) = histogram(index)
          dut.io.histogramIn.bits.index.poke(index.U)
          dut.io.histogramIn.bits.entry.symbol.poke(symbol.U)
          dut.io.histogramIn.bits.entry.frequency.poke(frequency.U)
          dut.io.histogramIn.bits.frameStart.poke((index == 0).B)
          dut.io.histogramIn.bits.frameEnd.poke(
            (index + 1 == histogram.length).B)
        }
        dut.io.codebookIn.valid.poke(codebookPending.nonEmpty.B)
        codebookPending.foreach { index =>
          val (symbol, code, length) = codebook(index)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(code.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke(
            (index + 1 == codebook.length).B)
        }
        dut.io.entropy.ready.poke(random.nextBoolean().B)

        val histogramRequest = dut.io.histogramRead.valid.peek().litToBoolean
        val histogramAddress =
          dut.io.histogramRead.bits.peek().litValue.toInt
        val histogramResponse = dut.io.histogramIn.valid.peek().litToBoolean &&
          dut.io.histogramIn.ready.peek().litToBoolean
        val codebookRequest = dut.io.codebookRead.valid.peek().litToBoolean
        val codebookAddress = dut.io.codebookRead.bits.peek().litValue.toInt
        val codebookResponse = dut.io.codebookIn.valid.peek().litToBoolean &&
          dut.io.codebookIn.ready.peek().litToBoolean
        val entropyFire = dut.io.entropy.valid.peek().litToBoolean &&
          dut.io.entropy.ready.peek().litToBoolean
        val entropyValue = if (entropyFire) {
          Some(dut.io.entropy.bits.bitCount.peek().litValue.toInt)
        } else None
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (histogramResponse) histogramPending = None
        if (codebookResponse) codebookPending = None
        if (histogramRequest) histogramPending = Some(histogramAddress)
        if (codebookRequest) codebookPending = Some(codebookAddress)
        entropyValue.foreach(value => entropyBits = Some(value))
        cycles += 1
      }
      entropyBits shouldBe Some(6)

      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.entropy.ready.poke(false.B)
      dut.io.reuse.bits.frameId.poke(9.U)
      dut.io.reuse.bits.encode.poke(true.B)
      dut.io.reuse.valid.poke(true.B)
      while (!dut.io.reuse.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.reuse.valid.poke(false.B)

      var treePending: Option[Int] = None
      var preorder = Vector.empty[Int]
      cycles = 0
      while (preorder.length < expectedPreorder.length && cycles < 500) {
        dut.io.treeIn.valid.poke(treePending.nonEmpty.B)
        treePending.foreach { index =>
          val node = nodes(index)
          dut.io.treeIn.bits.index.poke(index.U)
          dut.io.treeIn.bits.node.terminal.poke(node.terminal.B)
          dut.io.treeIn.bits.node.symbol.poke(node.symbol.U)
          dut.io.treeIn.bits.node.leftValid.poke((!node.terminal).B)
          dut.io.treeIn.bits.node.leftIndex.poke(node.left.U)
          dut.io.treeIn.bits.node.rightValid.poke((!node.terminal).B)
          dut.io.treeIn.bits.node.rightIndex.poke(node.right.U)
          dut.io.treeIn.bits.frameStart.poke((index == 0).B)
          dut.io.treeIn.bits.frameEnd.poke((index == 4).B)
        }
        dut.io.tree.ready.poke(random.nextBoolean().B)

        val request = dut.io.treeRead.valid.peek().litToBoolean
        val address = dut.io.treeRead.bits.peek().litValue.toInt
        val response = dut.io.treeIn.valid.peek().litToBoolean &&
          dut.io.treeIn.ready.peek().litToBoolean
        val outputFire = dut.io.tree.valid.peek().litToBoolean &&
          dut.io.tree.ready.peek().litToBoolean
        val source = if (outputFire) {
          Some(dut.io.tree.bits.sourceIndex.peek().litValue.toInt)
        } else None
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (response) treePending = None
        if (request) treePending = Some(address)
        source.foreach(value => preorder :+= value)
        cycles += 1
      }
      preorder shouldBe expectedPreorder

      dut.io.treeIn.valid.poke(false.B)
      dut.io.tree.ready.poke(false.B)
      codebookPending = None
      var symbolIndex = 0
      var bits = Vector.empty[Int]
      var starts = Vector.empty[Boolean]
      var ends = Vector.empty[Boolean]
      var completionSeen = false
      cycles = 0
      while ((!completionSeen || bits.length < expectedBits.length) &&
          cycles < 1000) {
        dut.io.codebookIn.valid.poke(codebookPending.nonEmpty.B)
        codebookPending.foreach { index =>
          val (symbol, code, length) = codebook(index)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(code.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke(
            (index + 1 == codebook.length).B)
        }
        val driveSymbol =
          symbolIndex < sourceSymbols.length && random.nextBoolean()
        dut.io.symbols.valid.poke(driveSymbol.B)
        if (symbolIndex < sourceSymbols.length) {
          dut.io.symbols.bits.symbol.poke(sourceSymbols(symbolIndex).U)
          dut.io.symbols.bits.frameStart.poke((symbolIndex == 0).B)
          dut.io.symbols.bits.frameEnd.poke(
            (symbolIndex + 1 == sourceSymbols.length).B)
        }
        dut.io.bits.ready.poke(random.nextBoolean().B)

        val request = dut.io.codebookRead.valid.peek().litToBoolean
        val address = dut.io.codebookRead.bits.peek().litValue.toInt
        val response = dut.io.codebookIn.valid.peek().litToBoolean &&
          dut.io.codebookIn.ready.peek().litToBoolean
        val symbolFire = dut.io.symbols.valid.peek().litToBoolean &&
          dut.io.symbols.ready.peek().litToBoolean
        val outputFire = dut.io.bits.valid.peek().litToBoolean &&
          dut.io.bits.ready.peek().litToBoolean
        val output = if (outputFire) {
          Some((
            dut.io.bits.bits.bit.peek().litValue.toInt,
            dut.io.bits.bits.frameStart.peek().litToBoolean,
            dut.io.bits.bits.frameEnd.peek().litToBoolean
          ))
        } else None
        val completed = dut.io.complete.valid.peek().litToBoolean
        if (completed) dut.io.complete.bits.expect(9.U)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (response) codebookPending = None
        if (request) codebookPending = Some(address)
        if (symbolFire) symbolIndex += 1
        output.foreach { value =>
          bits :+= value._1
          starts :+= value._2
          ends :+= value._3
        }
        completionSeen ||= completed
        cycles += 1
      }

      symbolIndex shouldBe sourceSymbols.length
      bits shouldBe expectedBits
      starts shouldBe Vector(true, false, false, false, false, false)
      ends shouldBe Vector(false, false, false, false, false, true)
      completionSeen shouldBe true
      dut.io.busy.expect(false.B)
    }
  }

  it should "drain an accepted entropy peer before exposing error and recover" in {
    test(new SparseHuffmanArtifactPhaseScheduler(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxCodeEntries = 8,
      maxCodeBits = 7,
      metadataBits = 8,
      validateTreeTraversal = true,
      validateCodebook = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.histogramRead.ready.poke(true.B)
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.treeRead.ready.poke(true.B)
      dut.io.treeIn.valid.poke(false.B)
      dut.io.entropy.ready.poke(true.B)
      dut.io.reuse.valid.poke(false.B)
      dut.io.tree.ready.poke(true.B)
      dut.io.symbols.valid.poke(false.B)
      dut.io.bits.ready.poke(true.B)
      dut.clock.step()

      def sendDescriptor(
          frameId: Int,
          symbolCount: Int,
          entryCount: Int
      ): Unit = {
        dut.io.descriptor.bits.frameId.poke(frameId.U)
        dut.io.descriptor.bits.symbolCount.poke(symbolCount.U)
        dut.io.descriptor.bits.entryCount.poke(entryCount.U)
        dut.io.descriptor.bits.symbolOffset.poke(0.U)
        dut.io.descriptor.bits.stateNum.poke((entryCount + 1).U)
        dut.io.descriptor.bits.nodeCount.poke((2 * entryCount - 1).U)
        dut.io.descriptor.bits.rootIndex.poke((2 * entryCount - 2).U)
        dut.io.descriptor.bits.metadata.poke(0.U)
        dut.io.descriptor.valid.poke(true.B)
        var waited = 0
        while (!dut.io.descriptor.ready.peekBoolean() && waited < 30) {
          dut.clock.step()
          waited += 1
        }
        assert(waited < 30)
        dut.clock.step()
        dut.io.descriptor.valid.poke(false.B)
      }

      sendDescriptor(frameId = 5, symbolCount = 2, entryCount = 2)

      var histogramRequested = false
      var codebookRequested = false
      var waited = 0
      while (!(histogramRequested && codebookRequested) && waited < 40) {
        histogramRequested ||= dut.io.histogramRead.valid.peekBoolean()
        codebookRequested ||= dut.io.codebookRead.valid.peekBoolean()
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        waited += 1
      }
      assert(histogramRequested && codebookRequested)

      // The histogram response is malformed, while the already-accepted
      // codebook request remains outstanding.
      dut.io.histogramIn.bits.index.poke(1.U)
      dut.io.histogramIn.bits.entry.symbol.poke(1.U)
      dut.io.histogramIn.bits.entry.frequency.poke(1.U)
      dut.io.histogramIn.bits.frameStart.poke(true.B)
      dut.io.histogramIn.bits.frameEnd.poke(false.B)
      dut.io.histogramIn.valid.poke(true.B)
      while (!dut.io.histogramIn.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.histogramIn.valid.poke(false.B)

      for (_ <- 0 until 5) {
        dut.io.error.valid.expect(false.B)
        dut.io.busy.expect(true.B)
        dut.clock.step()
      }

      // The scheduler must keep the counter/store response path alive through
      // its drain rather than resetting the child on the first error pulse.
      dut.io.codebookIn.bits.index.poke(0.U)
      dut.io.codebookIn.bits.entry.symbol.poke(1.U)
      dut.io.codebookIn.bits.entry.code.poke(0.U)
      dut.io.codebookIn.bits.entry.bitLength.poke(1.U)
      dut.io.codebookIn.bits.frameStart.poke(true.B)
      dut.io.codebookIn.bits.frameEnd.poke(false.B)
      dut.io.codebookIn.valid.poke(true.B)
      waited = 0
      while (!dut.io.codebookIn.ready.peekBoolean() && waited < 30) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        waited += 1
      }
      assert(waited < 30)
      dut.clock.step()
      dut.io.codebookIn.valid.poke(false.B)

      var errorSeen = false
      waited = 0
      while (!errorSeen && waited < 30) {
        if (dut.io.error.valid.peekBoolean()) {
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
          dut.io.busy.expect(false.B)
          errorSeen = true
        }
        dut.clock.step()
        waited += 1
      }
      assert(errorSeen)

      // A complete one-entry analysis-only frame proves that child reset,
      // scheduler state, and store-port ownership all recover cleanly.
      sendDescriptor(frameId = 6, symbolCount = 1, entryCount = 1)
      histogramRequested = false
      codebookRequested = false
      waited = 0
      while (!(histogramRequested && codebookRequested) && waited < 40) {
        histogramRequested ||= dut.io.histogramRead.valid.peekBoolean()
        codebookRequested ||= dut.io.codebookRead.valid.peekBoolean()
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        waited += 1
      }
      assert(histogramRequested && codebookRequested)

      var histogramPending = true
      var codebookPending = true
      var entropySeen = false
      waited = 0
      while (!entropySeen && waited < 80) {
        dut.io.histogramIn.valid.poke(histogramPending.B)
        dut.io.histogramIn.bits.index.poke(0.U)
        dut.io.histogramIn.bits.entry.symbol.poke(1.U)
        dut.io.histogramIn.bits.entry.frequency.poke(1.U)
        dut.io.histogramIn.bits.frameStart.poke(true.B)
        dut.io.histogramIn.bits.frameEnd.poke(true.B)
        dut.io.codebookIn.valid.poke(codebookPending.B)
        dut.io.codebookIn.bits.index.poke(0.U)
        dut.io.codebookIn.bits.entry.symbol.poke(1.U)
        dut.io.codebookIn.bits.entry.code.poke(0.U)
        dut.io.codebookIn.bits.entry.bitLength.poke(1.U)
        dut.io.codebookIn.bits.frameStart.poke(true.B)
        dut.io.codebookIn.bits.frameEnd.poke(true.B)

        val histogramFire =
          histogramPending && dut.io.histogramIn.ready.peekBoolean()
        val codebookFire =
          codebookPending && dut.io.codebookIn.ready.peekBoolean()
        if (dut.io.entropy.valid.peekBoolean()) {
          dut.io.entropy.bits.frameId.expect(6.U)
          dut.io.entropy.bits.bitCount.expect(1.U)
          entropySeen = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (histogramFire) histogramPending = false
        if (codebookFire) codebookPending = false
        waited += 1
      }
      dut.io.histogramIn.valid.poke(false.B)
      dut.io.codebookIn.valid.poke(false.B)
      assert(entropySeen)

      dut.io.reuse.bits.frameId.poke(6.U)
      dut.io.reuse.bits.encode.poke(false.B)
      dut.io.reuse.valid.poke(true.B)
      waited = 0
      while (!dut.io.reuse.ready.peekBoolean() && waited < 30) {
        dut.clock.step()
        waited += 1
      }
      assert(waited < 30)
      dut.clock.step()
      dut.io.reuse.valid.poke(false.B)

      var completeSeen = false
      waited = 0
      while (!completeSeen && waited < 10) {
        if (dut.io.complete.valid.peekBoolean()) {
          dut.io.complete.bits.expect(6.U)
          dut.io.busy.expect(false.B)
          completeSeen = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        waited += 1
      }
      assert(completeSeen)
    }
  }

}
