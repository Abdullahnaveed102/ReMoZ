/*
 * ReMoZ | coding | BoundedHuffmanTreeBuilderSpec
 *
 * - Emit the stable creation-order tree and hold it under stalls.
 * - Support all eight leaves without count-width overflow.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks stable topology, sparse symbols, maximum occupancy, and stalls. */
class BoundedHuffmanTreeBuilderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedHuffmanTreeBuilder"

  it should "emit the stable creation-order tree and hold it under stalls" in {
    test(new BoundedHuffmanTreeBuilder(8, 64, 8, 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.in.bits.frameId.poke(9.U)
      dut.io.in.bits.symbolCount.poke(4.U)
      dut.io.in.bits.alphabetOffset.poke(10.U)
      dut.io.in.bits.alphabetSize.poke(4.U)
      for (index <- 0 until 8) {
        dut.io.in.bits.frequencies(index).poke(
          (if (index < 4) 1 else 0).U
        )
      }
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      for (_ <- 0 until 3) {
        dut.io.out.bits.frameId.expect(9.U)
        dut.io.out.bits.symbolCount.expect(4.U)
        dut.io.out.bits.symbolOffset.expect(10.U)
        dut.io.out.bits.stateNum.expect(5.U)
        dut.io.out.bits.nodeCount.expect(7.U)
        dut.io.out.bits.rootIndex.expect(6.U)
        for (index <- 0 until 4) {
          dut.io.out.bits.nodes(index).terminal.expect(true.B)
          dut.io.out.bits.nodes(index).symbol.expect((10 + index).U)
        }
        val children = Seq((0, 1), (2, 3), (4, 5))
        children.zipWithIndex.foreach { case ((left, right), lane) =>
          val index = 4 + lane
          dut.io.out.bits.nodes(index).terminal.expect(false.B)
          dut.io.out.bits.nodes(index).leftValid.expect(true.B)
          dut.io.out.bits.nodes(index).leftIndex.expect(left.U)
          dut.io.out.bits.nodes(index).rightValid.expect(true.B)
          dut.io.out.bits.nodes(index).rightIndex.expect(right.U)
        }
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "support all eight leaves without count-width overflow" in {
    test(new BoundedHuffmanBuildArtifactBuilder(8, 64, 8, 8, 8)) {
      dut =>
        dut.io.in.valid.poke(false.B)
        dut.io.codebook.ready.poke(false.B)
        dut.io.tree.ready.poke(false.B)
        dut.io.in.bits.frameId.poke(10.U)
        dut.io.in.bits.symbolCount.poke(8.U)
        dut.io.in.bits.alphabetOffset.poke(100.U)
        dut.io.in.bits.alphabetSize.poke(8.U)
        for (index <- 0 until 8) {
          dut.io.in.bits.frequencies(index).poke(1.U)
        }
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var sawCodebook = false
        var sawTree = false
        var cycles = 0
        while ((!sawCodebook || !sawTree) && cycles < 300) {
          dut.io.error.valid.expect(false.B)
          if (dut.io.codebook.valid.peek().litToBoolean) {
            dut.io.codebook.bits.entryCount.expect(8.U)
            dut.io.codebook.bits.entries(0).bitLength.expect(3.U)
            dut.io.codebook.ready.poke(true.B)
            sawCodebook = true
          }
          if (dut.io.tree.valid.peek().litToBoolean) {
            dut.io.tree.bits.nodeCount.expect(15.U)
            dut.io.tree.bits.rootIndex.expect(14.U)
            dut.io.tree.ready.poke(true.B)
            sawTree = true
          }
          dut.clock.step()
          dut.io.codebook.ready.poke(false.B)
          dut.io.tree.ready.poke(false.B)
          cycles += 1
        }
        assert(sawCodebook && sawTree)
    }
  }
}
