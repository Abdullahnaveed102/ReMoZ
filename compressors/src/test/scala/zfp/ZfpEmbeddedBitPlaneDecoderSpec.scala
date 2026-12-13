/*
 * ReMoZ | zfp | ZfpEmbeddedBitPlaneDecoderSpec
 *
 * - Reconstruct records extracted from the local C core.
 * - Reject invalid counts, high padding, truncation, and extra bits.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ZfpEmbeddedGolden
import org.scalatest.flatspec.AnyFlatSpec

private object ZfpEmbeddedBitPlaneDecoderSpec {
  final case class Golden(
      coefficients: Seq[BigInt], precisionCode: Int,
      payloadBitCount: Int, payload: BigInt
  )
}

/** Checks exact C payload reconstruction and bounded malformed-record handling. */
class ZfpEmbeddedBitPlaneDecoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpEmbeddedBitPlaneDecoder"

  import ZfpEmbeddedBitPlaneDecoderSpec.Golden

  private val cVectors = Seq(
    Golden(Seq(0, 0, 0, 0), 0, 1, BigInt(0)),
    Golden(Seq(BigInt("80000000", 16), 0, 0, 0), 0, 3, BigInt(3)),
    Golden(Seq(0, 0, 0, BigInt("80000000", 16)), 0, 4, BigInt(1)),
    Golden(
      Seq(BigInt("80000000", 16), BigInt("40000000", 16),
        BigInt("20000000", 16), BigInt("10000000", 16)),
      3, 16, BigInt("8633", 16)
    ),
    Golden(
      Seq(BigInt("ffffffff", 16), BigInt("aaaaaaaa", 16),
        BigInt("55555555", 16), BigInt(1)),
      31, 130,
      BigInt("34d4d4d4d4d4d4d4d4d4d4d4d4d4d4daf", 16)
    )
  )

  private def send(
      dut: ZfpEmbeddedBitPlaneDecoder,
      precisionCode: Int,
      payloadBitCount: Int,
      payload: BigInt,
      blockIndex: Int,
      itemCount: Int = 4
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(82.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(itemCount.U)
    dut.io.in.bits.tag.lastBlock.poke((blockIndex == 4).B)
    dut.io.in.bits.precisionCode.poke(precisionCode.U)
    dut.io.in.bits.payloadBitCount.poke(payloadBitCount.U)
    dut.io.in.bits.payload.poke(payload.U)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "reconstruct records extracted from the local C core" in {
    test(new ZfpEmbeddedBitPlaneDecoder) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      cVectors.zipWithIndex.foreach { case (vector, index) =>
        send(
          dut, vector.precisionCode, vector.payloadBitCount, vector.payload,
          index, itemCount = index % 4 + 1
        )

        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 220) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 220)
        dut.io.out.bits.tag.frameId.expect(82.U)
        dut.io.out.bits.tag.blockIndex.expect(index.U)
        dut.io.out.bits.tag.itemCount.expect((index % 4 + 1).U)
        dut.io.out.bits.precisionCode.expect(vector.precisionCode.U)
        for (lane <- 0 until 4)
          dut.io.out.bits.coefficients(lane).expect(vector.coefficients(lane).U)

        // The completed output record must remain stable while backpressured.
        dut.clock.step(2)
        dut.io.out.valid.expect(true.B)
        for (lane <- 0 until 4)
          dut.io.out.bits.coefficients(lane).expect(vector.coefficients(lane).U)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }

  it should "reject invalid counts, high padding, truncation, and extra bits" in {
    test(new ZfpEmbeddedBitPlaneDecoder) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      val base = ZfpEmbeddedGolden.encode(Seq(
        BigInt("80000000", 16), BigInt("40000000", 16),
        BigInt("20000000", 16), BigInt("10000000", 16)
      ))
      val malformed = Seq(
        (base.precisionCode, 0, BigInt(0), 4),
        (base.precisionCode, 132, BigInt(0), 4),
        (base.precisionCode, base.payloadBitCount,
          base.payload | (BigInt(1) << base.payloadBitCount), 4),
        (base.precisionCode, base.payloadBitCount - 1,
          base.payload & ((BigInt(1) << (base.payloadBitCount - 1)) - 1), 4),
        (base.precisionCode, base.payloadBitCount + 1, base.payload, 4),
        (base.precisionCode, base.payloadBitCount, base.payload, 0)
      )

      malformed.zipWithIndex.foreach {
        case ((precisionCode, bitCount, payload, itemCount), index) =>
          send(dut, precisionCode, bitCount, payload, 20 + index, itemCount)
          var cycles = 0
          while (!dut.io.error.valid.peek().litToBoolean && cycles < 220) {
            dut.io.out.valid.expect(false.B)
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 220)
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          dut.io.out.valid.expect(false.B)
          dut.clock.step()
          dut.io.error.valid.expect(false.B)
          dut.io.in.ready.expect(true.B)
      }
    }
  }
}
