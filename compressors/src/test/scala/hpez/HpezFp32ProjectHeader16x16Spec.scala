/*
 * ReMoZ | hpez | HpezFp32ProjectHeader16x16Spec
 *
 * - Emit the exact canonical 72-byte little-endian header.
 * - Validate the header and restamp exactly its declared payload.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import modularhwcomp.formats.hpez.{
  HpezFp32ProjectContainerReader16x16,
  HpezFp32ProjectHeader16x16,
  HpezFp32ProjectHeaderSerializer16x16
}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Reciprocal and malformed-stream checks for the self-contained HPEZ header. */
class HpezFp32ProjectHeader16x16Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  private val Bounds = Vector(0.1, 0.05, 0.025, 0.0125).map(value =>
    BigInt(java.lang.Double.doubleToRawLongBits(value)))

  behavior of "HpezFp32ProjectHeaderSerializer16x16"

  it should "emit the exact canonical 72-byte little-endian header" in {
    test(new HpezFp32ProjectHeaderSerializer16x16) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.in.bits.frameId.poke(0x1234.U)
      dut.io.in.bits.sampleCount.poke(256.U)
      dut.io.in.bits.huffmanEntryCount.poke(1.U)
      dut.io.in.bits.huffmanNodeCount.poke(1.U)
      dut.io.in.bits.treeByteCount.poke(3.U)
      dut.io.in.bits.entropyBitCount.poke(256.U)
      dut.io.in.bits.entropyByteCount.poke(32.U)
      dut.io.in.bits.unpredictableCount.poke(0.U)
      dut.io.in.bits.unpredictableByteCount.poke(0.U)
      dut.io.in.bits.payloadByteCount.poke(35.U)
      Bounds.zipWithIndex.foreach { case (bits, index) =>
        dut.io.in.bits.levelErrorBoundBits(index).poke(bits.U)
      }
      dut.io.in.bits.isValid.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val bytes = ArrayBuffer.empty[Int]
      while (bytes.size < 72) {
        if (dut.io.out.valid.peekBoolean()) {
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect(bytes.isEmpty.B)
          dut.io.out.bits.frameEnd.expect((bytes.size == 71).B)
          bytes += dut.io.out.bits.data.peekInt().toInt
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      assert(bytes.take(8).toVector ==
        Vector(0x48, 0x50, 0x5a, 0x31, 1, 2, 32, 0))
      assert(bytes.slice(8, 16).toVector ==
        Vector(0x34, 0x12, 0x00, 0x01, 0x10, 0x00, 0x10, 0x00))
      assert(bytes.slice(16, 36).toVector ==
        Vector(
          1, 0, 1, 0, 3, 0, 32, 0, 0, 0, 0, 0,
          0, 1, 0, 0, 35, 0, 0, 0))
      assert(bytes.slice(68, 72).forall(_ == 0))
    }
  }

  behavior of "HpezFp32ProjectContainerReader16x16"

  it should "validate the header and restamp exactly its declared payload" in {
    val bytes = Array.fill(72)(0)
    bytes(0) = 0x48
    bytes(1) = 0x50
    bytes(2) = 0x5a
    bytes(3) = 0x31
    bytes(4) = 1
    bytes(5) = 2
    bytes(6) = 32
    bytes(8) = 0x34
    bytes(9) = 0x12
    bytes(11) = 1
    bytes(12) = 16
    bytes(14) = 16
    bytes(16) = 1
    bytes(18) = 1
    bytes(20) = 3
    bytes(22) = 32
    bytes(29) = 1
    bytes(32) = 35
    Bounds.zipWithIndex.foreach { case (bits, level) =>
      (0 until 8).foreach { index =>
        bytes(36 + 8 * level + index) =
          ((bits >> (8 * index)) & 0xff).toInt
      }
    }
    val payload = Vector.tabulate(35)(index => (index * 17 + 3) & 0xff)

    test(new HpezFp32ProjectContainerReader16x16) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.header.ready.poke(true.B)
      dut.io.payload.ready.poke(true.B)
      dut.clock.step()

      bytes.indices.foreach { index =>
        dut.io.in.bits.data.poke(bytes(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      while (!dut.io.header.valid.peekBoolean()) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.header.bits.frameId.expect(0x1234.U)
      dut.io.header.bits.sampleCount.expect(256.U)
      dut.io.header.bits.payloadByteCount.expect(35.U)
      dut.io.header.bits.isValid.expect(true.B)
      dut.clock.step()

      val observed = ArrayBuffer.empty[Int]
      payload.indices.foreach { index =>
        dut.io.in.bits.data.poke(payload(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke(false.B)
        dut.io.in.bits.frameEnd.poke((index == payload.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
        dut.io.payload.valid.expect(true.B)
        dut.io.payload.bits.frameStart.expect((index == 0).B)
        dut.io.payload.bits.frameEnd.expect((index == payload.size - 1).B)
        observed += dut.io.payload.bits.data.peekInt().toInt
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      assert(observed.toVector == payload)
      dut.io.error.valid.expect(false.B)
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject a noncanonical reserved header byte" in {
    test(new HpezFp32ProjectContainerReader16x16) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.header.ready.poke(true.B)
      dut.io.payload.ready.poke(true.B)
      dut.clock.step()

      (0 until 72).foreach { index =>
        val value =
          if (index == 0) 0x48
          else if (index == 1) 0x50
          else if (index == 2) 0x5a
          else if (index == 3) 0x31
          else if (index == 4) 1
          else if (index == 5) 2
          else if (index == 6) 32
          else if (index == 68) 1
          else 0
        dut.io.in.bits.data.poke(value.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      var sawError = false
      for (_ <- 0 until 4) {
        sawError ||= dut.io.error.valid.peekBoolean()
        dut.clock.step()
      }
      assert(sawError)
      dut.io.header.valid.expect(false.B)
      dut.io.busy.expect(false.B)
    }
  }
}
