/*
 * ReMoZ | peh | PredictiveEscapeCandidateSelectorAddressedSpec
 *
 * - Match exact PEH1 costs with independently stalled scalar inputs.
 * - Reject mismatched scalar artifacts and recover without stale state.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.PredictiveEscapeMode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PredictiveEscapeCandidateSelectorAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  behavior of "PredictiveEscapeCandidateSelectorAddressed"

  it should "match exact PEH1 costs with independently stalled scalar inputs" in {
    test(new PredictiveEscapeCandidateSelectorAddressed(
      sampleBits = 16,
      maxFrameSamples = 64,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      metadataBits = 16
    )) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.entropy.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      // Entropy may arrive before the store descriptor.
      dut.io.entropy.bits.frameId.poke(11.U)
      dut.io.entropy.bits.symbolCount.poke(8.U)
      dut.io.entropy.bits.entryCount.poke(2.U)
      dut.io.entropy.bits.bitCount.poke(8.U)
      dut.io.entropy.valid.poke(true.B)
      dut.io.entropy.ready.expect(true.B)
      dut.clock.step()
      dut.io.entropy.valid.poke(false.B)
      dut.clock.step(2)

      dut.io.descriptor.bits.frameId.poke(11.U)
      dut.io.descriptor.bits.symbolCount.poke(8.U)
      dut.io.descriptor.bits.entryCount.poke(2.U)
      dut.io.descriptor.bits.symbolOffset.poke(0.U)
      dut.io.descriptor.bits.stateNum.poke(3.U)
      dut.io.descriptor.bits.nodeCount.poke(3.U)
      dut.io.descriptor.bits.rootIndex.poke(2.U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      dut.clock.step()
      dut.clock.step()

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.frameId.expect(11.U)
      dut.io.out.bits.mode.expect(PredictiveEscapeMode.huffman)
      dut.io.out.bits.sampleCount.expect(8.U)
      dut.io.out.bits.sideCount.expect(0.U)
      dut.io.out.bits.leafCount.expect(2.U)
      dut.io.out.bits.treeByteCount.expect(5.U)
      dut.io.out.bits.entropyBitCount.expect(8.U)
      dut.io.out.bits.rawPayloadBytes.expect(16.U)
      dut.io.out.bits.fixedPayloadBytes.expect(7.U)
      dut.io.out.bits.huffmanPayloadBytes.expect(6.U)
      dut.io.out.bits.selectedPayloadBytes.expect(6.U)
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject mismatched scalar artifacts and recover without stale state" in {
    test(new PredictiveEscapeCandidateSelectorAddressed(
      sampleBits = 16,
      maxFrameSamples = 64,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      metadataBits = 16
    )) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.entropy.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      def pokeDescriptor(frameId: Int, samples: Int, entries: Int,
          sideCount: Int): Unit = {
        val nodes = 2 * entries - 1
        dut.io.descriptor.bits.frameId.poke(frameId.U)
        dut.io.descriptor.bits.symbolCount.poke(samples.U)
        dut.io.descriptor.bits.entryCount.poke(entries.U)
        dut.io.descriptor.bits.symbolOffset.poke(0.U)
        dut.io.descriptor.bits.stateNum.poke((entries + 1).U)
        dut.io.descriptor.bits.nodeCount.poke(nodes.U)
        dut.io.descriptor.bits.rootIndex.poke((nodes - 1).U)
        dut.io.descriptor.bits.metadata.poke(sideCount.U)
      }

      pokeDescriptor(3, 8, 2, 0)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.entropy.bits.frameId.poke(4.U)
      dut.io.entropy.bits.symbolCount.poke(8.U)
      dut.io.entropy.bits.entryCount.poke(2.U)
      dut.io.entropy.bits.bitCount.poke(8.U)
      dut.io.entropy.valid.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      dut.io.entropy.valid.poke(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      // One-symbol raw case: raw=2, fixed=3, Huffman=5 bytes.
      pokeDescriptor(9, 1, 1, 1)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.entropy.bits.frameId.poke(9.U)
      dut.io.entropy.bits.symbolCount.poke(1.U)
      dut.io.entropy.bits.entryCount.poke(1.U)
      dut.io.entropy.bits.bitCount.poke(1.U)
      dut.io.entropy.valid.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      dut.io.entropy.valid.poke(false.B)
      dut.clock.step()
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.mode.expect(PredictiveEscapeMode.raw)
      dut.io.out.bits.rawPayloadBytes.expect(2.U)
      dut.io.out.bits.fixedPayloadBytes.expect(3.U)
      dut.io.out.bits.huffmanPayloadBytes.expect(5.U)
      dut.io.out.bits.selectedPayloadBytes.expect(2.U)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }
}
