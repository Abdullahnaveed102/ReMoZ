/*
 * ReMoZ | coding | FixedWidthDenseSideFrameUnpackerSpec
 *
 * - Reconstruct the canonical vector record through output stalls.
 * - Reject payload padding and side-cardinality corruption.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Locks exact unpacking and rejection of noncanonical packed records. */
class FixedWidthDenseSideFrameUnpackerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "FixedWidthDenseSideFrameUnpacker"

  private val codes = Seq(0, 64, 65, 0, 63)
  private val needsSide = Seq(true, false, false, true, false)
  private val payload = codes.zipWithIndex.foldLeft(BigInt(0)) {
    case (value, (code, index)) => value | (BigInt(code) << (7 * index))
  }
  private val bitmap = (BigInt(1) << 0) | (BigInt(1) << 3)

  private def pokePacked(
      dut: FixedWidthDenseSideFrameUnpacker,
      corruptPayloadPadding: Boolean = false,
      corruptCardinality: Boolean = false
  ): Unit = {
    dut.io.in.bits.frameId.poke(9.U)
    dut.io.in.bits.denseCount.poke(codes.size.U)
    dut.io.in.bits.sideCount.poke(2.U)
    dut.io.in.bits.metadata.poke(0x5ab.U)
    val actualPayload = if (corruptPayloadPadding)
      payload | (BigInt(1) << (7 * 6)) else payload
    dut.io.in.bits.densePayload.poke(actualPayload.U)
    dut.io.in.bits.denseNeedsSide.poke(
      (if (corruptCardinality) bitmap | (BigInt(1) << 2) else bitmap).U)
    for (index <- 0 until 8) {
      dut.io.in.bits.sideData(index).poke(
        (if (index == 0) 100 else if (index == 1) 60000 else 0).U)
    }
  }

  it should "reconstruct the canonical vector record through output stalls" in {
    test(new FixedWidthDenseSideFrameUnpacker(
      7, 16, 8, 8, frameIdBits = 8, metadataBits = 12
    )) { dut =>
      pokePacked(dut)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)

      for (_ <- 0 until 3) {
        dut.io.out.valid.expect(true.B)
        dut.io.in.ready.expect(false.B)
        for (index <- codes.indices) {
          dut.io.out.bits.denseData(index).expect(codes(index).U)
          dut.io.out.bits.denseNeedsSide(index).expect(needsSide(index).B)
        }
        dut.io.out.bits.denseData(6).expect(0.U)
        dut.io.out.bits.denseNeedsSide(6).expect(false.B)
        dut.io.out.bits.sideData(0).expect(100.U)
        dut.io.out.bits.sideData(1).expect(60000.U)
        dut.io.out.bits.sideData(2).expect(0.U)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject payload padding and side-cardinality corruption" in {
    Seq((true, false), (false, true)).foreach {
      case (corruptPadding, corruptCardinality) =>
        test(new FixedWidthDenseSideFrameUnpacker(
          7, 16, 8, 8, frameIdBits = 8, metadataBits = 12
        )) { dut =>
          pokePacked(dut, corruptPadding, corruptCardinality)
          dut.io.in.valid.poke(true.B)
          dut.io.out.ready.poke(false.B)

          dut.io.in.ready.expect(true.B)
          dut.io.out.valid.expect(false.B)
          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          dut.clock.step()
        }
    }
  }
}
