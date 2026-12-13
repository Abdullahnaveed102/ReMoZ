/*
 * ReMoZ | coding | SparseHuffmanArtifactConsumersSpec
 *
 * - Traverse retained creation-order nodes in preorder under stalls.
 * - Reject a mismatched tree response and recover for a new frame.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Random

class SparseHuffmanArtifactConsumersSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  private case class TreeNode(
      terminal: Boolean,
      symbol: Int = 0,
      left: Int = 0,
      right: Int = 0
  )

  behavior of "SparseHuffmanTreePreorderAddressed"

  it should "traverse retained creation-order nodes in preorder under stalls" in {
    test(new SparseHuffmanTreePreorderAddressed(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxCodeEntries = 8,
      metadataBits = 8,
      validateTraversal = true
    )) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.treeRead.ready.poke(false.B)
      dut.io.treeIn.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.descriptor.bits.frameId.poke(19.U)
      dut.io.descriptor.bits.symbolCount.poke(6.U)
      dut.io.descriptor.bits.entryCount.poke(3.U)
      dut.io.descriptor.bits.symbolOffset.poke(1.U)
      dut.io.descriptor.bits.stateNum.poke(4.U)
      dut.io.descriptor.bits.nodeCount.poke(5.U)
      dut.io.descriptor.bits.rootIndex.poke(4.U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      while (!dut.io.descriptor.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      val nodes = Vector(
        TreeNode(terminal = true, symbol = 1),
        TreeNode(terminal = true, symbol = 2),
        TreeNode(terminal = true, symbol = 3),
        TreeNode(terminal = false, left = 0, right = 1),
        TreeNode(terminal = false, left = 3, right = 2)
      )
      val expectedSources = Vector(4, 3, 0, 1, 2)
      val random = new Random(0x51a7)
      var pending: Option[Int] = None
      var observed = Vector.empty[(Int, Int, Boolean, Boolean)]
      var cycles = 0

      while (observed.length < expectedSources.length && cycles < 500) {
        dut.io.treeRead.ready.poke(random.nextBoolean().B)
        dut.io.out.ready.poke(random.nextBoolean().B)
        dut.io.treeIn.valid.poke(
          (pending.nonEmpty && random.nextBoolean()).B)
        pending.foreach { address =>
          val node = nodes(address)
          dut.io.treeIn.bits.index.poke(address.U)
          dut.io.treeIn.bits.node.terminal.poke(node.terminal.B)
          dut.io.treeIn.bits.node.symbol.poke(node.symbol.U)
          dut.io.treeIn.bits.node.leftValid.poke((!node.terminal).B)
          dut.io.treeIn.bits.node.leftIndex.poke(node.left.U)
          dut.io.treeIn.bits.node.rightValid.poke((!node.terminal).B)
          dut.io.treeIn.bits.node.rightIndex.poke(node.right.U)
          dut.io.treeIn.bits.frameStart.poke((address == 0).B)
          dut.io.treeIn.bits.frameEnd.poke((address == 4).B)
        }

        val requestFire =
          dut.io.treeRead.valid.peek().litToBoolean &&
            dut.io.treeRead.ready.peek().litToBoolean
        val requestedAddress = dut.io.treeRead.bits.peek().litValue.toInt
        val responseFire =
          dut.io.treeIn.valid.peek().litToBoolean &&
            dut.io.treeIn.ready.peek().litToBoolean
        val outputFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        val output = if (outputFire) {
          Some((
            dut.io.out.bits.visitIndex.peek().litValue.toInt,
            dut.io.out.bits.sourceIndex.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        } else {
          None
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (requestFire) {
          pending shouldBe empty
          pending = Some(requestedAddress)
        }
        if (responseFire) pending = None
        output.foreach(value => observed :+= value)
        cycles += 1
      }

      observed.map(_._1) shouldBe expectedSources.indices.toVector
      observed.map(_._2) shouldBe expectedSources
      observed.map(_._3) shouldBe Vector(true, false, false, false, false)
      observed.map(_._4) shouldBe Vector(false, false, false, false, true)
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject a mismatched tree response and recover for a new frame" in {
    test(new SparseHuffmanTreePreorderAddressed(
      symbolBits = 3,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      metadataBits = 4,
      validateTraversal = true
    )) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.treeRead.ready.poke(true.B)
      dut.io.treeIn.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      def sendDescriptor(frameId: Int, symbols: Int, entries: Int): Unit = {
        val nodes = 2 * entries - 1
        dut.io.descriptor.bits.frameId.poke(frameId.U)
        dut.io.descriptor.bits.symbolCount.poke(symbols.U)
        dut.io.descriptor.bits.entryCount.poke(entries.U)
        dut.io.descriptor.bits.symbolOffset.poke(1.U)
        dut.io.descriptor.bits.stateNum.poke(2.U)
        dut.io.descriptor.bits.nodeCount.poke(nodes.U)
        dut.io.descriptor.bits.rootIndex.poke((nodes - 1).U)
        dut.io.descriptor.bits.metadata.poke(0.U)
        dut.io.descriptor.valid.poke(true.B)
        while (!dut.io.descriptor.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
        dut.io.descriptor.valid.poke(false.B)
      }

      sendDescriptor(1, 2, 2)
      while (!dut.io.treeRead.valid.peek().litToBoolean) dut.clock.step()
      dut.io.treeRead.bits.expect(2.U)
      dut.clock.step()
      dut.io.treeIn.bits.index.poke(1.U)
      dut.io.treeIn.bits.node.terminal.poke(true.B)
      dut.io.treeIn.bits.node.symbol.poke(1.U)
      dut.io.treeIn.bits.node.leftValid.poke(false.B)
      dut.io.treeIn.bits.node.leftIndex.poke(0.U)
      dut.io.treeIn.bits.node.rightValid.poke(false.B)
      dut.io.treeIn.bits.node.rightIndex.poke(0.U)
      dut.io.treeIn.bits.frameStart.poke(false.B)
      dut.io.treeIn.bits.frameEnd.poke(false.B)
      dut.io.treeIn.valid.poke(true.B)
      dut.io.treeIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.treeIn.valid.poke(false.B)

      sendDescriptor(2, 1, 1)
      while (!dut.io.treeRead.valid.peek().litToBoolean) dut.clock.step()
      dut.io.treeRead.bits.expect(0.U)
      dut.clock.step()
      dut.io.treeIn.bits.index.poke(0.U)
      dut.io.treeIn.bits.node.terminal.poke(true.B)
      dut.io.treeIn.bits.node.symbol.poke(5.U)
      dut.io.treeIn.bits.node.leftValid.poke(false.B)
      dut.io.treeIn.bits.node.leftIndex.poke(0.U)
      dut.io.treeIn.bits.node.rightValid.poke(false.B)
      dut.io.treeIn.bits.node.rightIndex.poke(0.U)
      dut.io.treeIn.bits.frameStart.poke(true.B)
      dut.io.treeIn.bits.frameEnd.poke(true.B)
      dut.io.treeIn.valid.poke(true.B)
      dut.clock.step()
      dut.io.treeIn.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.sourceIndex.expect(0.U)
      dut.io.out.bits.node.symbol.expect(5.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }

  it should "report a late repeated-node fault after a partial prefix and recover" in {
    test(new SparseHuffmanTreePreorderAddressed(
      symbolBits = 3,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      metadataBits = 4,
      validateTraversal = true
    )) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.treeRead.ready.poke(true.B)
      dut.io.treeIn.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      def sendDescriptor(
          frameId: Int,
          symbolCount: Int,
          entryCount: Int
      ): Unit = {
        val nodeCount = 2 * entryCount - 1
        dut.io.descriptor.bits.frameId.poke(frameId.U)
        dut.io.descriptor.bits.symbolCount.poke(symbolCount.U)
        dut.io.descriptor.bits.entryCount.poke(entryCount.U)
        dut.io.descriptor.bits.symbolOffset.poke(0.U)
        dut.io.descriptor.bits.stateNum.poke(2.U)
        dut.io.descriptor.bits.nodeCount.poke(nodeCount.U)
        dut.io.descriptor.bits.rootIndex.poke((nodeCount - 1).U)
        dut.io.descriptor.bits.metadata.poke(0.U)
        dut.io.descriptor.valid.poke(true.B)
        dut.io.descriptor.ready.expect(true.B)
        dut.clock.step()
        dut.io.descriptor.valid.poke(false.B)
      }

      def sendNode(
          address: Int,
          nodeCount: Int,
          node: TreeNode
      ): Unit = {
        var cycles = 0
        while (!dut.io.treeRead.valid.peek().litToBoolean && cycles < 30) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 30)
        dut.io.treeRead.bits.expect(address.U)
        dut.clock.step()

        dut.io.treeIn.bits.index.poke(address.U)
        dut.io.treeIn.bits.node.terminal.poke(node.terminal.B)
        dut.io.treeIn.bits.node.symbol.poke(node.symbol.U)
        dut.io.treeIn.bits.node.leftValid.poke((!node.terminal).B)
        dut.io.treeIn.bits.node.leftIndex.poke(node.left.U)
        dut.io.treeIn.bits.node.rightValid.poke((!node.terminal).B)
        dut.io.treeIn.bits.node.rightIndex.poke(node.right.U)
        dut.io.treeIn.bits.frameStart.poke((address == 0).B)
        dut.io.treeIn.bits.frameEnd.poke((address == nodeCount - 1).B)
        dut.io.treeIn.valid.poke(true.B)
        dut.io.treeIn.ready.expect(true.B)
        dut.clock.step()
        dut.io.treeIn.valid.poke(false.B)
      }

      def acceptNode(
          visit: Int,
          source: Int,
          frameStart: Boolean,
          frameEnd: Boolean
      ): Unit = {
        dut.io.error.valid.expect(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.visitIndex.expect(visit.U)
        dut.io.out.bits.sourceIndex.expect(source.U)
        dut.io.out.bits.frameStart.expect(frameStart.B)
        dut.io.out.bits.frameEnd.expect(frameEnd.B)
        dut.clock.step()
      }

      // Every node is locally shape-valid and the stored leaf count is three,
      // but node zero has two parents and node two is unreachable.
      val nodes = Vector(
        TreeNode(terminal = true, symbol = 1),
        TreeNode(terminal = true, symbol = 2),
        TreeNode(terminal = true, symbol = 3),
        TreeNode(terminal = false, left = 0, right = 1),
        TreeNode(terminal = false, left = 3, right = 0)
      )

      sendDescriptor(frameId = 60, symbolCount = 3, entryCount = 3)
      for ((source, visit) <- Vector(4, 3, 0, 1).zipWithIndex) {
        sendNode(source, nodes.size, nodes(source))
        acceptNode(
          visit,
          source,
          frameStart = visit == 0,
          frameEnd = false
        )
      }

      // The second visit to node zero is consumed and rejected. Four earlier
      // beats have already escaped, none carrying a terminal marker.
      sendNode(0, nodes.size, nodes(0))
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.busy.expect(false.B)

      // Recovery is legal during the registered error pulse.
      sendDescriptor(frameId = 61, symbolCount = 1, entryCount = 1)
      dut.io.error.valid.expect(false.B)
      sendNode(
        address = 0,
        nodeCount = 1,
        node = TreeNode(terminal = true, symbol = 5)
      )
      acceptNode(
        visit = 0,
        source = 0,
        frameStart = true,
        frameEnd = true
      )
      dut.io.busy.expect(false.B)
    }
  }


  behavior of "SparseHuffmanPrefixEncoderReadClient"

  it should "load an addressed codebook and reproduce exact MSB-first bits" in {
    test(new SparseHuffmanPrefixEncoderReadClient(
      symbolBits = 3,
      maxFrameSymbols = 16,
      maxCodeEntries = 8,
      maxCodeBits = 7,
      metadataBits = 8,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.codebookRead.ready.poke(false.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.descriptor.bits.frameId.poke(7.U)
      dut.io.descriptor.bits.symbolCount.poke(4.U)
      dut.io.descriptor.bits.entryCount.poke(3.U)
      dut.io.descriptor.bits.symbolOffset.poke(1.U)
      dut.io.descriptor.bits.stateNum.poke(4.U)
      dut.io.descriptor.bits.nodeCount.poke(5.U)
      dut.io.descriptor.bits.rootIndex.poke(4.U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      while (!dut.io.descriptor.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      val entries = Vector(
        (1, 0, 1),
        (2, 2, 2),
        (3, 3, 2)
      )
      val symbols = Vector(1, 2, 3, 1)
      val expectedBits = Vector(0, 1, 0, 1, 1, 0)
      val random = new Random(0xc0de)
      var pending: Option[Int] = None
      var symbolIndex = 0
      var bits = Vector.empty[Int]
      var starts = Vector.empty[Boolean]
      var ends = Vector.empty[Boolean]
      var cycles = 0

      while (bits.length < expectedBits.length && cycles < 1000) {
        dut.io.codebookRead.ready.poke(random.nextBoolean().B)
        dut.io.codebookIn.valid.poke(
          (pending.nonEmpty && random.nextBoolean()).B)
        pending.foreach { index =>
          val (symbol, code, length) = entries(index)
          dut.io.codebookIn.bits.index.poke(index.U)
          dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
          dut.io.codebookIn.bits.entry.code.poke(code.U)
          dut.io.codebookIn.bits.entry.bitLength.poke(length.U)
          dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
          dut.io.codebookIn.bits.frameEnd.poke(
            (index + 1 == entries.length).B)
        }
        val driveSymbol =
          symbolIndex < symbols.length && random.nextBoolean()
        dut.io.in.valid.poke(driveSymbol.B)
        if (symbolIndex < symbols.length) {
          dut.io.in.bits.symbol.poke(symbols(symbolIndex).U)
          dut.io.in.bits.frameStart.poke((symbolIndex == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (symbolIndex + 1 == symbols.length).B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val requestFire =
          dut.io.codebookRead.valid.peek().litToBoolean &&
            dut.io.codebookRead.ready.peek().litToBoolean
        val requested = dut.io.codebookRead.bits.peek().litValue.toInt
        val responseFire =
          dut.io.codebookIn.valid.peek().litToBoolean &&
            dut.io.codebookIn.ready.peek().litToBoolean
        val symbolFire =
          dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
        val outputFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        val output = if (outputFire) {
          Some((
            dut.io.out.bits.bit.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        } else None
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (requestFire) pending = Some(requested)
        if (responseFire) pending = None
        if (symbolFire) symbolIndex += 1
        output.foreach { value =>
          bits :+= value._1
          starts :+= value._2
          ends :+= value._3
        }
        cycles += 1
      }

      bits shouldBe expectedBits
      starts shouldBe Vector(true, false, false, false, false, false)
      ends shouldBe Vector(false, false, false, false, false, true)
      symbolIndex shouldBe symbols.length
      dut.io.busy.expect(false.B)
    }
  }
  it should "reject a mismatched registered response and recover" in {
    test(new SparseHuffmanPrefixEncoderReadClient(
      symbolBits = 3,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 4,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      def sendDescriptor(frameId: Int): Unit = {
        dut.io.descriptor.bits.frameId.poke(frameId.U)
        dut.io.descriptor.bits.symbolCount.poke(1.U)
        dut.io.descriptor.bits.entryCount.poke(1.U)
        dut.io.descriptor.bits.symbolOffset.poke(0.U)
        dut.io.descriptor.bits.stateNum.poke(1.U)
        dut.io.descriptor.bits.nodeCount.poke(1.U)
        dut.io.descriptor.bits.rootIndex.poke(0.U)
        dut.io.descriptor.bits.metadata.poke(0.U)
        dut.io.descriptor.valid.poke(true.B)
        while (!dut.io.descriptor.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
        dut.io.descriptor.valid.poke(false.B)
      }

      def sendEntry(
          index: Int,
          symbol: Int,
          code: Int,
          frameStart: Boolean,
          frameEnd: Boolean
      ): Unit = {
        dut.io.codebookIn.bits.index.poke(index.U)
        dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
        dut.io.codebookIn.bits.entry.code.poke(code.U)
        dut.io.codebookIn.bits.entry.bitLength.poke(1.U)
        dut.io.codebookIn.bits.frameStart.poke(frameStart.B)
        dut.io.codebookIn.bits.frameEnd.poke(frameEnd.B)
        dut.io.codebookIn.valid.poke(true.B)
        while (!dut.io.codebookIn.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
        dut.io.codebookIn.valid.poke(false.B)
      }

      sendDescriptor(1)
      while (!dut.io.codebookRead.valid.peek().litToBoolean) dut.clock.step()
      dut.io.codebookRead.bits.expect(0.U)
      dut.clock.step()
      sendEntry(1, 3, 0, frameStart = true, frameEnd = true)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      sendDescriptor(2)
      while (!dut.io.codebookRead.valid.peek().litToBoolean) dut.clock.step()
      dut.io.codebookRead.bits.expect(0.U)
      dut.clock.step()
      sendEntry(0, 5, 1, frameStart = true, frameEnd = true)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()

      dut.io.in.bits.symbol.poke(5.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.bit.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }
  it should "distinguish descriptor-only recovery from response-abort reset" in {
    test(new SparseHuffmanPrefixEncoderReadClient(
      symbolBits = 2,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 4,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      def pokeDescriptor(frameId: Int, symbolCount: Int): Unit = {
        dut.io.descriptor.bits.frameId.poke(frameId.U)
        dut.io.descriptor.bits.symbolCount.poke(symbolCount.U)
        dut.io.descriptor.bits.entryCount.poke(1.U)
        dut.io.descriptor.bits.symbolOffset.poke(0.U)
        dut.io.descriptor.bits.stateNum.poke(1.U)
        dut.io.descriptor.bits.nodeCount.poke(1.U)
        dut.io.descriptor.bits.rootIndex.poke(0.U)
        dut.io.descriptor.bits.metadata.poke(0.U)
      }

      // A malformed descriptor never enters the child. Its delayed error pulse
      // therefore overlaps legal acceptance of the next clean descriptor.
      pokeDescriptor(frameId = 1, symbolCount = 0)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.busy.expect(false.B)

      pokeDescriptor(frameId = 2, symbolCount = 1)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
      dut.io.busy.expect(true.B)

      // A zero-latency response is illegal: request acceptance must establish
      // the registered outstanding state before the response can transfer.
      dut.io.codebookRead.valid.expect(true.B)
      dut.io.codebookIn.bits.index.poke(0.U)
      dut.io.codebookIn.bits.entry.symbol.poke(1.U)
      dut.io.codebookIn.bits.entry.code.poke(0.U)
      dut.io.codebookIn.bits.entry.bitLength.poke(1.U)
      dut.io.codebookIn.bits.frameStart.poke(true.B)
      dut.io.codebookIn.bits.frameEnd.poke(true.B)
      dut.io.codebookIn.valid.poke(true.B)
      dut.io.codebookIn.ready.expect(true.B)
      dut.clock.step()

      dut.io.codebookIn.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.busy.expect(false.B)
      pokeDescriptor(frameId = 3, symbolCount = 1)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(false.B)

      // The child reset is active during that error pulse. Admission reopens
      // only after the following edge applies the reset.
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      dut.io.busy.expect(true.B)
    }
  }

  it should "retain busy without a timeout while an accepted read is silent" in {
    test(new SparseHuffmanPrefixEncoderReadClient(
      symbolBits = 2,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 4,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.descriptor.bits.frameId.poke(7.U)
      dut.io.descriptor.bits.symbolCount.poke(1.U)
      dut.io.descriptor.bits.entryCount.poke(1.U)
      dut.io.descriptor.bits.symbolOffset.poke(0.U)
      dut.io.descriptor.bits.stateNum.poke(1.U)
      dut.io.descriptor.bits.nodeCount.poke(1.U)
      dut.io.descriptor.bits.rootIndex.poke(0.U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      dut.io.codebookRead.valid.expect(true.B)
      dut.clock.step()
      for (_ <- 0 until 12) {
        dut.io.busy.expect(true.B)
        dut.io.error.valid.expect(false.B)
        dut.io.codebookRead.valid.expect(false.B)
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "report a late missing symbol without rolling back prior bits" in {
    test(new SparseHuffmanPrefixEncoderReadClient(
      symbolBits = 2,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 4,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.descriptor.bits.frameId.poke(9.U)
      dut.io.descriptor.bits.symbolCount.poke(2.U)
      dut.io.descriptor.bits.entryCount.poke(2.U)
      dut.io.descriptor.bits.symbolOffset.poke(1.U)
      dut.io.descriptor.bits.stateNum.poke(2.U)
      dut.io.descriptor.bits.nodeCount.poke(3.U)
      dut.io.descriptor.bits.rootIndex.poke(2.U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      val entries = Vector((1, 0), (2, 1))
      entries.zipWithIndex.foreach { case ((symbol, code), index) =>
        var waitCycles = 0
        while (!dut.io.codebookRead.valid.peek().litToBoolean &&
            waitCycles < 100) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          waitCycles += 1
        }
        waitCycles should be < 100
        dut.io.codebookRead.bits.expect(index.U)
        dut.clock.step()

        dut.io.codebookIn.bits.index.poke(index.U)
        dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
        dut.io.codebookIn.bits.entry.code.poke(code.U)
        dut.io.codebookIn.bits.entry.bitLength.poke(1.U)
        dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
        dut.io.codebookIn.bits.frameEnd.poke((index == 1).B)
        dut.io.codebookIn.valid.poke(true.B)
        dut.io.codebookIn.ready.expect(true.B)
        dut.clock.step()
        dut.io.codebookIn.valid.poke(false.B)
      }

      var waitCycles = 0
      while (!dut.io.in.ready.peek().litToBoolean && waitCycles < 100) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        waitCycles += 1
      }
      waitCycles should be < 100

      dut.io.in.bits.symbol.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      waitCycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && waitCycles < 20) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        waitCycles += 1
      }
      waitCycles should be < 20
      dut.io.out.bits.bit.expect(0.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.clock.step()

      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.in.bits.symbol.poke(3.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 10) {
        dut.io.out.valid.expect(false.B)
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
          dut.io.busy.expect(false.B)
          sawError = true
        } else {
          dut.clock.step()
          cycles += 1
        }
      }
      sawError shouldBe true
    }
  }

  it should "drain a read accepted with a delayed child entry fault" in {
    test(new SparseHuffmanPrefixEncoderReadClient(
      symbolBits = 2,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 4,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.descriptor.bits.frameId.poke(12.U)
      dut.io.descriptor.bits.symbolCount.poke(3.U)
      dut.io.descriptor.bits.entryCount.poke(3.U)
      dut.io.descriptor.bits.symbolOffset.poke(0.U)
      dut.io.descriptor.bits.stateNum.poke(3.U)
      dut.io.descriptor.bits.nodeCount.poke(5.U)
      dut.io.descriptor.bits.rootIndex.poke(4.U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      def acceptRead(index: Int): Unit = {
        var cycles = 0
        while (!dut.io.codebookRead.valid.peek().litToBoolean &&
            cycles < 100) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        cycles should be < 100
        dut.io.codebookRead.bits.expect(index.U)
        dut.clock.step()
      }

      def returnEntry(
          index: Int,
          symbol: Int,
          code: Int,
          frameStart: Boolean,
          frameEnd: Boolean
      ): Unit = {
        dut.io.codebookIn.bits.index.poke(index.U)
        dut.io.codebookIn.bits.entry.symbol.poke(symbol.U)
        dut.io.codebookIn.bits.entry.code.poke(code.U)
        dut.io.codebookIn.bits.entry.bitLength.poke(1.U)
        dut.io.codebookIn.bits.frameStart.poke(frameStart.B)
        dut.io.codebookIn.bits.frameEnd.poke(frameEnd.B)
        dut.io.codebookIn.valid.poke(true.B)
        dut.io.codebookIn.ready.expect(true.B)
        dut.clock.step()
        dut.io.codebookIn.valid.poke(false.B)
      }

      acceptRead(0)
      returnEntry(
        index = 0,
        symbol = 1,
        code = 0,
        frameStart = true,
        frameEnd = false
      )

      // The second entry repeats symbol 1. The child discovers that fault only
      // after the buffered entry has transferred and the synchronous table
      // lookup has returned.
      acceptRead(1)
      returnEntry(
        index = 1,
        symbol = 1,
        code = 1,
        frameStart = false,
        frameEnd = false
      )

      // Releasing the buffered duplicate exposes the next read in the same
      // cycle as (or before) the delayed duplicate-symbol fault. That read is
      // accepted and therefore creates a response obligation even though the
      // frame is being aborted.
      acceptRead(2)
      dut.io.error.valid.expect(false.B)
      dut.io.busy.expect(true.B)
      dut.io.descriptor.ready.expect(false.B)

      for (_ <- 0 until 5) {
        dut.io.error.valid.expect(false.B)
        dut.io.busy.expect(true.B)
        dut.io.descriptor.ready.expect(false.B)
        dut.io.codebookRead.valid.expect(false.B)
        dut.clock.step()
      }

      // The eventual store response is consumed only to discharge the
      // obligation. Its contents are ignored; the saved child fault is then
      // reported and descriptor admission remains closed for that pulse.
      returnEntry(
        index = 2,
        symbol = 2,
        code = 1,
        frameStart = false,
        frameEnd = true
      )
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.busy.expect(false.B)
      dut.io.descriptor.ready.expect(false.B)

      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.io.descriptor.ready.expect(true.B)
    }
  }

}
