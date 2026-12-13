/*
 * ReMoZ | coding | HuffmanTreeMsbByteDecoderSpec
 *
 * - Walk a loaded tree and preserve output under random stalls.
 * - Reject nonzero padding and recover with a one-symbol tree.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exercises streamed tree loading, exact byte termination, stalls, and reuse. */
class HuffmanTreeMsbByteDecoderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HuffmanTreeMsbByteDecoder"

  private val MaxFrame = 16
  private val MaxNodes = 7
  private val MaxBytes = 16

  private case class Node(
      terminal: Boolean,
      left: Int,
      right: Int,
      symbol: Int
  )

  private val tree = Seq(
    Node(terminal = false, 1, 2, 0),
    Node(terminal = true, 0, 0, 3),
    Node(terminal = false, 3, 4, 0),
    Node(terminal = true, 0, 0, 5),
    Node(terminal = false, 5, 6, 0),
    Node(terminal = true, 0, 0, 9),
    Node(terminal = true, 0, 0, 12)
  )

  private def configure(
      dut: HuffmanTreeMsbByteDecoder,
      frameId: Int,
      symbolCount: Int,
      byteCount: Int,
      nodes: Seq[Node],
      exactBitCount: Int = 0
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(symbolCount.U)
    dut.io.cfg.bits.nodeCount.poke(nodes.size.U)
    dut.io.cfg.bits.byteCount.poke(byteCount.U)
    dut.io.cfg.bits.bitCount.poke(exactBitCount.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    for ((node, index) <- nodes.zipWithIndex) {
      dut.io.node.bits.index.poke(index.U)
      dut.io.node.bits.terminal.poke(node.terminal.B)
      dut.io.node.bits.left.poke(node.left.U)
      dut.io.node.bits.right.poke(node.right.U)
      dut.io.node.bits.symbol.poke(node.symbol.U)
      dut.io.node.bits.frameStart.poke((index == 0).B)
      dut.io.node.bits.frameEnd.poke((index == nodes.size - 1).B)
      dut.io.node.valid.poke(true.B)
      while (!dut.io.node.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
    }
    dut.io.node.valid.poke(false.B)
  }

  private def driveByte(
      bits: ByteBeat,
      bytes: Seq[Int],
      index: Int
  ): Unit = {
    bits.data.poke(bytes.lift(index).getOrElse(0).U)
    bits.nBytes.poke(1.U)
    bits.frameStart.poke((index == 0).B)
    bits.frameEnd.poke((index == bytes.size - 1).B)
  }

  it should "walk a loaded tree and preserve output under random stalls" in {
    test(new HuffmanTreeMsbByteDecoder(
      8,
      MaxFrame,
      MaxNodes,
      MaxBytes
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val random = new Random(0x54524545)
      dut.io.cfg.valid.poke(false.B)
      dut.io.node.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      configure(dut, 5, 4, 2, tree, exactBitCount = 9)
      val bytes = Seq(0x5b, 0x80) // 0 | 10 | 110 | 111, zero padded.
      val expected = Seq(3, 5, 9, 12)
      val observed = ArrayBuffer.empty[Int]
      var send = 0
      var cycles = 0
      while (observed.size < expected.size && cycles < 1000) {
        val outReady = random.nextBoolean()
        dut.io.out.ready.poke(outReady.B)
        dut.io.in.valid.poke((send < bytes.size).B)
        driveByte(dut.io.in.bits, bytes, send)
        dut.io.error.valid.expect(false.B)
        val inFire =
          send < bytes.size && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && outReady) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == expected.size - 1).B
          )
          observed += dut.io.out.bits.symbol.peek().litValue.toInt
        }
        dut.clock.step()
        if (inFire) send += 1
        cycles += 1
      }

      assert(cycles < 1000)
      assert(send == bytes.size)
      assert(observed.toSeq == expected)
    }
  }

  it should "reject nonzero padding and recover with a one-symbol tree" in {
    test(new HuffmanTreeMsbByteDecoder(
      8,
      MaxFrame,
      MaxNodes,
      MaxBytes
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.node.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      configure(dut, 6, 4, 2, tree)
      val malformed = Seq(0x5b, 0x81)
      val observed = ArrayBuffer.empty[Int]
      var send = 0
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 500) {
        dut.io.in.valid.poke((send < malformed.size).B)
        driveByte(dut.io.in.bits, malformed, send)
        val inFire =
          send < malformed.size && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.symbol.peek().litValue.toInt
        }
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          sawError = true
        }
        dut.clock.step()
        if (inFire) send += 1
        cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      assert(sawError)
      assert(observed.toSeq == Seq(3, 5, 9))
      dut.clock.step()

      configure(
        dut,
        frameId = 7,
        symbolCount = 3,
        byteCount = 1,
        nodes = Seq(Node(terminal = true, 0, 0, 7))
      )
      dut.io.in.valid.poke(true.B)
      driveByte(dut.io.in.bits, Seq(0), 0)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val recovered = ArrayBuffer.empty[Int]
      cycles = 0
      while (recovered.size < 3 && cycles < 100) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          recovered += dut.io.out.bits.symbol.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(recovered.toSeq == Seq(7, 7, 7))
    }
  }


  it should "reject invalid control then decode an ordered non-preorder tree" in {
    test(new HuffmanTreeMsbByteDecoder(
      8,
      MaxFrame,
      MaxNodes,
      MaxBytes
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.node.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def offerConfig(
          symbolCount: Int,
          nodeCount: Int,
          byteCount: Int,
          bitCount: Int,
          expectError: Boolean
      ): Unit = {
        dut.io.cfg.bits.frameId.poke(15.U)
        dut.io.cfg.bits.symbolCount.poke(symbolCount.U)
        dut.io.cfg.bits.nodeCount.poke(nodeCount.U)
        dut.io.cfg.bits.byteCount.poke(byteCount.U)
        dut.io.cfg.bits.bitCount.poke(bitCount.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        dut.io.error.valid.expect(expectError.B)
        if (expectError) {
          dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
        }
        dut.clock.step()
      }

      // An even node count cannot describe a full binary tree.
      offerConfig(2, 2, 1, 2, expectError = true)

      // A legal command followed by an out-of-order first node is terminal.
      offerConfig(2, 3, 1, 2, expectError = false)
      dut.io.node.bits.index.poke(1.U)
      dut.io.node.bits.terminal.poke(false.B)
      dut.io.node.bits.left.poke(1.U)
      dut.io.node.bits.right.poke(2.U)
      dut.io.node.bits.symbol.poke(0.U)
      dut.io.node.bits.frameStart.poke(true.B)
      dut.io.node.bits.frameEnd.poke(false.B)
      dut.io.node.valid.poke(true.B)
      dut.io.node.ready.expect(true.B)
      dut.clock.step()
      dut.io.node.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()

      // Node order is exact index order, but full preorder layout is not an RTL
      // requirement: the root's left child may be index 2 and right child 1.
      val nonPreorder = Seq(
        Node(terminal = false, left = 2, right = 1, symbol = 0),
        Node(terminal = true, left = 0, right = 0, symbol = 5),
        Node(terminal = true, left = 0, right = 0, symbol = 3)
      )
      configure(
        dut,
        frameId = 16,
        symbolCount = 2,
        byteCount = 1,
        nodes = nonPreorder,
        exactBitCount = 2
      )

      dut.io.in.valid.poke(true.B)
      driveByte(dut.io.in.bits, Seq(0x40), 0) // codes 0 then 1.
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < 2 && cycles < 100) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.symbol.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      assert(observed.toSeq == Seq(3, 5))
    }
  }
}
