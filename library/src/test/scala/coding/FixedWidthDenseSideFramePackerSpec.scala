/*
 * ReMoZ | coding | FixedWidthDenseSideFramePackerSpec
 *
 * - Pack a canonical record and remain stable under backpressure.
 * - Consume and reject noncanonical vector padding.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Locks LSB-first packing, canonical padding, stalls, and rejection behavior. */
class FixedWidthDenseSideFramePackerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "FixedWidthDenseSideFramePacker"

  private val codes = Seq(0, 64, 65, 0, 63)
  private val needsSide = Seq(true, false, false, true, false)
  private val sideValues = Seq(100, 60000)
  private val expectedPayload = codes.zipWithIndex.foldLeft(BigInt(0)) {
    case (payload, (code, index)) => payload | (BigInt(code) << (7 * index))
  }
  private val expectedBitmap = needsSide.zipWithIndex.foldLeft(BigInt(0)) {
    case (bitmap, (true, index)) => bitmap | (BigInt(1) << index)
    case (bitmap, _) => bitmap
  }

  private def pokeCanonical(
      dut: FixedWidthDenseSideFramePacker,
      corruptPadding: Boolean = false
  ): Unit = {
    dut.io.in.bits.frameId.poke(9.U)
    dut.io.in.bits.denseCount.poke(codes.size.U)
    dut.io.in.bits.sideCount.poke(sideValues.size.U)
    dut.io.in.bits.metadata.poke(0x5ab.U)
    for (index <- 0 until 8) {
      val used = index < codes.size
      val value = if (used) codes(index)
        else if (corruptPadding && index == 6) 1 else 0
      dut.io.in.bits.denseData(index).poke(value.U)
      dut.io.in.bits.denseNeedsSide(index).poke(
        (used && needsSide(index)).B)
      dut.io.in.bits.sideData(index).poke(
        (if (index < sideValues.size) sideValues(index) else 0).U)
    }
  }

  it should "pack a canonical record and remain stable under backpressure" in {
    test(new FixedWidthDenseSideFramePacker(
      7, 16, 8, 8, frameIdBits = 8, metadataBits = 12
    )) { dut =>
      pokeCanonical(dut)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)

      for (_ <- 0 until 4) {
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.frameId.expect(9.U)
        dut.io.out.bits.denseCount.expect(codes.size.U)
        dut.io.out.bits.sideCount.expect(sideValues.size.U)
        dut.io.out.bits.metadata.expect(0x5ab.U)
        dut.io.out.bits.densePayload.expect(expectedPayload.U)
        dut.io.out.bits.denseNeedsSide.expect(expectedBitmap.U)
        dut.io.out.bits.sideData(0).expect(100.U)
        dut.io.out.bits.sideData(1).expect(60000.U)
        dut.io.out.bits.sideData(2).expect(0.U)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "consume and reject noncanonical vector padding" in {
    test(new FixedWidthDenseSideFramePacker(
      7, 16, 8, 8, frameIdBits = 8, metadataBits = 12
    )) { dut =>
      pokeCanonical(dut, corruptPadding = true)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)

      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
