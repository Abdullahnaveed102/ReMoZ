/*
 * ReMoZ | coding | BoundedSparseHuffmanTreeBuilderSpec
 *
 * - Build distant leaves in sorted creation order.
 * - Reject noncanonical unsorted records.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Proves sparse symbols survive deterministic Huffman topology construction. */
class BoundedSparseHuffmanTreeBuilderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedSparseHuffmanTreeBuilder"

  it should "build distant leaves in sorted creation order" in {
    test(new BoundedSparseHuffmanTreeBuilder(16, 8, 3)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.in.bits.frameId.poke(9.U)
      dut.io.in.bits.symbolCount.poke(4.U)
      dut.io.in.bits.entryCount.poke(3.U)
      Seq((0, 1), (32768, 2), (65535, 1)).zipWithIndex.foreach {
        case ((symbol, frequency), index) =>
          dut.io.in.bits.entries(index).symbol.poke(symbol.U)
          dut.io.in.bits.entries(index).frequency.poke(frequency.U)
      }
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 30) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 30)
      dut.io.out.bits.frameId.expect(9.U)
      dut.io.out.bits.symbolCount.expect(4.U)
      dut.io.out.bits.symbolOffset.expect(0.U)
      dut.io.out.bits.stateNum.expect(65537.U)
      dut.io.out.bits.nodeCount.expect(5.U)
      dut.io.out.bits.rootIndex.expect(4.U)
      Seq(0, 32768, 65535).zipWithIndex.foreach {
        case (symbol, index) =>
          dut.io.out.bits.nodes(index).terminal.expect(true.B)
          dut.io.out.bits.nodes(index).symbol.expect(symbol.U)
      }
      dut.io.out.bits.nodes(3).terminal.expect(false.B)
      dut.io.out.bits.nodes(3).leftIndex.expect(0.U)
      dut.io.out.bits.nodes(3).rightIndex.expect(2.U)
      dut.io.out.bits.nodes(4).terminal.expect(false.B)
      dut.io.out.bits.nodes(4).leftIndex.expect(1.U)
      dut.io.out.bits.nodes(4).rightIndex.expect(3.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject noncanonical unsorted records" in {
    test(new BoundedSparseHuffmanTreeBuilder(16, 8, 3)) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.frameId.poke(10.U)
      dut.io.in.bits.symbolCount.poke(2.U)
      dut.io.in.bits.entryCount.poke(2.U)
      dut.io.in.bits.entries(0).symbol.poke(32768.U)
      dut.io.in.bits.entries(0).frequency.poke(1.U)
      dut.io.in.bits.entries(1).symbol.poke(0.U)
      dut.io.in.bits.entries(1).frequency.poke(1.U)
      dut.io.in.bits.entries(2).symbol.poke(0.U)
      dut.io.in.bits.entries(2).frequency.poke(0.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
