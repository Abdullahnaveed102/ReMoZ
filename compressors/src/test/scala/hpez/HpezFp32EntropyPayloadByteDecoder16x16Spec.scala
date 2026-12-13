/*
 * ReMoZ | hpez | HpezFp32EntropyPayloadByteDecoder16x16Spec
 *
 * - Reconstruct a constant tile from tree entropy and raw-side bytes.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import org.scalatest.flatspec.AnyFlatSpec

/** All-byte-section proof using an exactly predictable constant FP32 tile. */
class HpezFp32EntropyPayloadByteDecoder16x16Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HpezFp32EntropyPayloadByteDecoder16x16"

  it should "reconstruct a constant tile from tree entropy and raw-side bytes" in {
    val frameId = 95
    val valueBits = BigInt("3fc00000", 16) // +1.5f
    // Preorder branch, UInt16 leaf 0, UInt16 leaf 32768.
    val treeBytes = Vector(0, 1, 0, 0, 1, 0, 128)
    // First code is zero for the raw anchor; 255 following codes are one.
    val entropyBytes = Vector(0x7f) ++ Vector.fill(31)(0xff)
    val sideBytes = Vector(0x00, 0x00, 0xc0, 0x3f)
    val bounds = Vector(
      BigInt("3f016345785d8a9a", 16),
      BigInt("3f0745d1745d1746", 16),
      BigInt("3f0d208a5a912e32", 16),
      BigInt("3f1179ec9cbd821e", 16))

    test(new HpezFp32EntropyPayloadByteDecoder16x16)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq(
          "--output-split", "0", "--output-split-cfuncs", "0")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.config.valid.poke(false.B)
      dut.io.treeBytes.valid.poke(false.B)
      dut.io.entropyBytes.valid.poke(false.B)
      dut.io.unpredictableBytes.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.config.bits.frameId.poke(frameId.U)
      dut.io.config.bits.leafCount.poke(2.U)
      dut.io.config.bits.treeByteCount.poke(treeBytes.size.U)
      dut.io.config.bits.entropyBitCount.poke(256.U)
      dut.io.config.bits.entropyByteCount.poke(entropyBytes.size.U)
      bounds.zipWithIndex.foreach { case (bound, index) =>
        dut.io.config.bits.levelErrorBoundBits(index).poke(bound.U)
      }
      dut.io.config.bits.unpredictableCount.poke(1.U)
      dut.io.config.valid.poke(true.B)
      while (!dut.io.config.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      treeBytes.zipWithIndex.foreach { case (byte, index) =>
        dut.io.treeBytes.bits.data.poke(byte.U)
        dut.io.treeBytes.bits.nBytes.poke(1.U)
        dut.io.treeBytes.bits.frameStart.poke((index == 0).B)
        dut.io.treeBytes.bits.frameEnd.poke((index == treeBytes.size - 1).B)
        dut.io.treeBytes.valid.poke(true.B)
        while (!dut.io.treeBytes.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
        dut.io.treeBytes.valid.poke(false.B)
      }

      var entropyIndex = 0
      var sideIndex = 0
      var outputCount = 0
      var cycles = 0
      while (outputCount < 256 && cycles < 1000000) {
        val haveEntropy = entropyIndex < entropyBytes.size
        dut.io.entropyBytes.valid.poke(haveEntropy.B)
        if (haveEntropy) {
          dut.io.entropyBytes.bits.data.poke(entropyBytes(entropyIndex).U)
          dut.io.entropyBytes.bits.nBytes.poke(1.U)
          dut.io.entropyBytes.bits.frameStart.poke((entropyIndex == 0).B)
          dut.io.entropyBytes.bits.frameEnd.poke(
            (entropyIndex == entropyBytes.size - 1).B)
        }
        val haveSide = sideIndex < sideBytes.size
        dut.io.unpredictableBytes.valid.poke(haveSide.B)
        if (haveSide) {
          dut.io.unpredictableBytes.bits.data.poke(sideBytes(sideIndex).U)
          dut.io.unpredictableBytes.bits.nBytes.poke(1.U)
          dut.io.unpredictableBytes.bits.frameStart.poke((sideIndex == 0).B)
          dut.io.unpredictableBytes.bits.frameEnd.poke(
            (sideIndex == sideBytes.size - 1).B)
        }
        val entropyFire = haveEntropy && dut.io.entropyBytes.ready.peekBoolean()
        val sideFire = haveSide && dut.io.unpredictableBytes.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          dut.io.out.bits.samples(0).expect(valueBits.U)
          dut.io.out.bits.frameStart.expect((outputCount == 0).B)
          dut.io.out.bits.frameEnd.expect((outputCount == 255).B)
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (entropyFire) entropyIndex += 1
        if (sideFire) sideIndex += 1
        if (outFire) outputCount += 1
        cycles += 1
      }
      assert(cycles < 1000000)
      assert(entropyIndex == entropyBytes.size)
      assert(sideIndex == sideBytes.size)
      assert(outputCount == 256)
      dut.io.entropyBytes.valid.poke(false.B)
      dut.io.unpredictableBytes.valid.poke(false.B)
      dut.clock.step(3)
      dut.io.busy.expect(false.B)
    }
  }
}
