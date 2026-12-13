/*
 * ReMoZ | sz3 | Sz3HuffmanCodebookRecoverySpec
 *
 * - Recover the executable right-aligned prefix table.
 * - Reject duplicate leaves and recover for a clean tree.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.Sz3HuffmanTreeMetadata
import org.scalatest.flatspec.AnyFlatSpec

/** Locks preorder path reconstruction, symbol restoration, and validation. */
class Sz3HuffmanCodebookRecoverySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3HuffmanTreeToCodebook"

  private def pokeTree(
      tree: Sz3HuffmanTreeMetadata,
      duplicateFinalLeaf: Boolean = false
  ): Unit = {
    tree.frameId.poke(19.U)
    tree.symbolCount.poke(6.U)
    tree.symbolOffset.poke(100.U)
    tree.nodeCount.poke(5.U)
    tree.halfStateNum.poke(2.U)

    val left = Seq(1, 0, 3, 0, 0)
    val right = Seq(2, 0, 4, 0, 0)
    val values = Seq(0, 0, 0, 1, if (duplicateFinalLeaf) 1 else 2)
    val terminal = Seq(false, true, false, true, true)
    for (index <- tree.left.indices) {
      tree.left(index).poke(left.lift(index).getOrElse(0).U)
      tree.right(index).poke(right.lift(index).getOrElse(0).U)
      tree.values(index).poke(values.lift(index).getOrElse(0).U)
      tree.terminal(index).poke(
        terminal.lift(index).getOrElse(false).B
      )
    }
  }

  it should "recover the executable right-aligned prefix table" in {
    test(new Sz3HuffmanTreeToCodebook(
      16, 32, 3, 4, trustValidatedInput = true
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      pokeTree(dut.io.in.bits)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.out.bits.frameId.expect(19.U)
      dut.io.out.bits.symbolCount.expect(6.U)
      dut.io.out.bits.entryCount.expect(3.U)
      dut.io.out.bits.entries(0).symbol.expect(100.U)
      dut.io.out.bits.entries(0).code.expect(0.U)
      dut.io.out.bits.entries(0).bitLength.expect(1.U)
      dut.io.out.bits.entries(1).symbol.expect(101.U)
      dut.io.out.bits.entries(1).code.expect(2.U)
      dut.io.out.bits.entries(1).bitLength.expect(2.U)
      dut.io.out.bits.entries(2).symbol.expect(102.U)
      dut.io.out.bits.entries(2).code.expect(3.U)
      dut.io.out.bits.entries(2).bitLength.expect(2.U)

      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject duplicate leaves and recover for a clean tree" in {
    test(new Sz3HuffmanTreeToCodebook(16, 32, 3, 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      pokeTree(dut.io.in.bits, duplicateFinalLeaf = true)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)

      pokeTree(dut.io.in.bits)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 0
      var sawOutput = false
      while (!sawOutput && cycles < 100) {
        dut.io.error.valid.expect(false.B)
        sawOutput = dut.io.out.valid.peek().litToBoolean
        dut.clock.step()
        cycles += 1
      }
      assert(sawOutput)
    }
  }
}
