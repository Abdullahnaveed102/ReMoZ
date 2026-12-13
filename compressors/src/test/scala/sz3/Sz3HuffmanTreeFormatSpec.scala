/*
 * ReMoZ | sz3 | Sz3HuffmanTreeFormatSpec
 *
 * - Serialize the exact mixed-endian local byte layout.
 * - Parse that layout and recover every preorder array.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Byte-oracle and inverse checks for the local SZ3 Huffman tree record. */
class Sz3HuffmanTreeFormatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the SZ3 Huffman tree format modules"

  private val expected = Seq(
    0x0a, 0x00, 0x00, 0x00, // signed offset LE32
    0x00, 0x00, 0x00, 0x03, // node count BE32
    0x00, 0x00, 0x00, 0x01, // half-state count BE32
    0x00,                   // endian marker
    0x01, 0x00, 0x00,       // L
    0x02, 0x00, 0x00,       // R
    0x00, 0x00, 0x00, 0x00, // C[0]
    0x00, 0x00, 0x00, 0x00, // C[1]
    0x01, 0x00, 0x00, 0x00, // C[2]
    0x00, 0x01, 0x01        // terminal
  )

  it should "serialize the exact mixed-endian local byte layout" in {
    test(new Sz3HuffmanTreeSerializer(64, 2)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.frameId.poke(4.U)
      dut.io.in.bits.symbolCount.poke(8.U)
      dut.io.in.bits.symbolOffset.poke(10.U)
      dut.io.in.bits.nodeCount.poke(3.U)
      dut.io.in.bits.halfStateNum.poke(1.U)
      for (index <- 0 until 3) {
        dut.io.in.bits.left(index).poke((if (index == 0) 1 else 0).U)
        dut.io.in.bits.right(index).poke((if (index == 0) 2 else 0).U)
        dut.io.in.bits.values(index).poke((if (index == 2) 1 else 0).U)
        dut.io.in.bits.terminal(index).poke((index != 0).B)
      }
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < expected.size && cycles < 300) {
        val ready = cycles % 3 != 1
        dut.io.out.ready.poke(ready.B)
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == expected.size - 1).B
          )
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.toSeq == expected)
    }
  }

  it should "parse that layout and recover every preorder array" in {
    test(new Sz3HuffmanTreeParser(64, 2, useIncrementalValidation = true)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(4.U)
      dut.io.cfg.bits.symbolCount.poke(8.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      expected.zipWithIndex.foreach { case (value, index) =>
        dut.io.in.bits.data.poke(value.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == expected.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.frameId.expect(4.U)
      dut.io.out.bits.symbolCount.expect(8.U)
      dut.io.out.bits.symbolOffset.expect(10.U)
      dut.io.out.bits.nodeCount.expect(3.U)
      dut.io.out.bits.halfStateNum.expect(1.U)
      for (index <- 0 until 3) {
        dut.io.out.bits.left(index).expect((if (index == 0) 1 else 0).U)
        dut.io.out.bits.right(index).expect((if (index == 0) 2 else 0).U)
        dut.io.out.bits.values(index).expect((if (index == 2) 1 else 0).U)
        dut.io.out.bits.terminal(index).expect((index != 0).B)
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "convert a creation-order reusable tree to SZ3 preorder" in {
    test(new Sz3HuffmanTreePreorderAdapter(16, 64, 2)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.frameId.poke(7.U)
      dut.io.in.bits.symbolCount.poke(8.U)
      dut.io.in.bits.symbolOffset.poke(10.U)
      dut.io.in.bits.stateNum.poke(3.U)
      dut.io.in.bits.nodeCount.poke(3.U)
      dut.io.in.bits.rootIndex.poke(2.U)

      for (index <- 0 until 3) {
        val leaf = index < 2
        dut.io.in.bits.nodes(index).terminal.poke(leaf.B)
        dut.io.in.bits.nodes(index).symbol.poke(
          (if (leaf) 10 + index else 0).U
        )
        dut.io.in.bits.nodes(index).leftValid.poke((index == 2).B)
        dut.io.in.bits.nodes(index).leftIndex.poke(0.U)
        dut.io.in.bits.nodes(index).rightValid.poke((index == 2).B)
        dut.io.in.bits.nodes(index).rightIndex.poke(
          (if (index == 2) 1 else 0).U
        )
      }
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 20) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20)
      dut.io.out.bits.left(0).expect(1.U)
      dut.io.out.bits.right(0).expect(2.U)
      dut.io.out.bits.terminal(0).expect(false.B)
      dut.io.out.bits.terminal(1).expect(true.B)
      dut.io.out.bits.values(1).expect(0.U)
      dut.io.out.bits.terminal(2).expect(true.B)
      dut.io.out.bits.values(2).expect(1.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
