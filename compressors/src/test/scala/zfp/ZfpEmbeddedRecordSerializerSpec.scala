/*
 * ReMoZ | zfp | ZfpEmbeddedRecordSerializerSpec
 *
 * - Place the precision prefix before every embedded payload.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.{ZfpEmbeddedGolden, ZfpStreamGolden}
import org.scalatest.flatspec.AnyFlatSpec

/** Checks that bounded records become exact C-ordered physical fields. */
class ZfpEmbeddedRecordSerializerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpEmbeddedRecordSerializer"

  it should "place the precision prefix before every embedded payload" in {
    test(new ZfpEmbeddedRecordSerializer) { dut =>
      val records = Seq(
        ZfpEmbeddedGolden.Record(0, 0, 1),
        ZfpEmbeddedGolden.Record(0, 3, 3),
        ZfpEmbeddedGolden.Record(3, BigInt("8633", 16), 16),
        ZfpEmbeddedGolden.Record(
          31,
          BigInt("34d4d4d4d4d4d4d4d4d4d4d4d4d4d4daf", 16),
          130
        )
      )

      dut.io.out.ready.poke(true.B)
      records.zipWithIndex.foreach { case (record, index) =>
        dut.io.in.bits.tag.frameId.poke(91.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(
          (if (index == records.size - 1) 2 else 4).U)
        dut.io.in.bits.tag.lastBlock.poke((index == records.size - 1).B)
        dut.io.in.bits.precisionCode.poke(record.precisionCode.U)
        dut.io.in.bits.payload.poke(record.payload.U)
        dut.io.in.bits.payloadBitCount.poke(record.payloadBitCount.U)
        dut.io.in.valid.poke(true.B)

        val expected = ZfpStreamGolden.recordField(
          record, index, lastBlock = index == records.size - 1)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.data.expect(expected.data.U)
        dut.io.out.bits.bitCount.expect(expected.bitCount.U)
        dut.io.out.bits.frameStart.expect(expected.frameStart.B)
        dut.io.out.bits.frameEnd.expect(expected.frameEnd.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
