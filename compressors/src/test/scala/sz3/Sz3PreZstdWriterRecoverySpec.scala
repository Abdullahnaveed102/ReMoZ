/*
 * ReMoZ | sz3 | Sz3PreZstdWriterRecoverySpec
 *
 * - Reject a malformed tree and accept a clean pair immediately.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies malformed tree metadata cannot partially start staged assembly. */
class Sz3PreZstdWriterRecoverySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3PreZstdPayloadWriter atomic child startup"

  private def pokeDescriptor(
      descriptor: Sz3StagedPayloadDescriptor,
      frameId: Int
  ): Unit = {
    descriptor.frameId.poke(frameId.U)
    descriptor.sampleCount.poke(2.U)
    descriptor.blockSize.poke(4.U)
    descriptor.interpolationId.poke(0.U)
    descriptor.traversalDirection.poke(0.U)
    descriptor.anchorStride.poke(8.U)
    descriptor.ebAlphaBits.poke(0.U)
    descriptor.ebBetaBits.poke(0.U)
    descriptor.errorBoundBits.poke(0.U)
    descriptor.quantizerRadius.poke(32768.U)
    descriptor.unpredictableCount.poke(0.U)
    descriptor.treeByteCount.poke(20.U)
    descriptor.entropyByteCount.poke(1.U)
  }

  private def pokeTree(
      tree: Sz3HuffmanTreeMetadata,
      frameId: Int,
      malformed: Boolean
  ): Unit = {
    tree.frameId.poke(frameId.U)
    tree.symbolCount.poke(2.U)
    tree.symbolOffset.poke(32768.U)
    tree.nodeCount.poke(1.U)
    tree.halfStateNum.poke(32768.U)
    for (index <- tree.left.indices) {
      tree.left(index).poke(
        (if (index == 0 && malformed) 1 else 0).U
      )
      tree.right(index).poke(0.U)
      tree.values(index).poke(0.U)
      tree.terminal(index).poke((index == 0).B)
    }
  }

  it should "reject a malformed tree and accept a clean pair immediately" in {
    test(new Sz3PreZstdPayloadWriter(8, 4, 16)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.tree.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.entropy.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      pokeDescriptor(dut.io.cfg.bits, 1)
      pokeTree(dut.io.tree.bits, 1, malformed = true)
      dut.io.cfg.valid.poke(true.B)
      dut.io.tree.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.tree.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.tree.valid.poke(false.B)
      dut.clock.step()

      pokeDescriptor(dut.io.cfg.bits, 2)
      pokeTree(dut.io.tree.bits, 2, malformed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.io.tree.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.tree.valid.poke(false.B)

      var entropySent = false
      var outputBytes = 0
      var cycles = 0
      while (outputBytes < 102 && cycles < 500) {
        dut.io.entropy.valid.poke((!entropySent).B)
        dut.io.entropy.bits.data.poke(0.U)
        dut.io.entropy.bits.nBytes.poke(1.U)
        dut.io.entropy.bits.frameStart.poke(true.B)
        dut.io.entropy.bits.frameEnd.poke(true.B)
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) outputBytes += 1
        val entropyFire =
          !entropySent && dut.io.entropy.ready.peek().litToBoolean
        dut.clock.step()
        if (entropyFire) entropySent = true
        cycles += 1
      }
      assert(cycles < 500)
      assert(outputBytes == 102)
    }
  }
}
