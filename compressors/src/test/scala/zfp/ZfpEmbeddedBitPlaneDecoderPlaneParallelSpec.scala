/*
 * ReMoZ | zfp | ZfpEmbeddedBitPlaneDecoderPlaneParallelSpec
 *
 * - Match directed and random records in one cycle per plane.
 * - Reject truncation extra bits high padding and invalid tags.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ZfpEmbeddedGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/**
  * Proves exact plane-parallel decoding, bounded latency, stalled output, and
  * malformed-record recovery against the independent embedded-code model.
  */
class ZfpEmbeddedBitPlaneDecoderPlaneParallelSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpEmbeddedBitPlaneDecoderPlaneParallel"

  private val Mask32 = (BigInt(1) << 32) - 1

  private def send(
      dut: ZfpEmbeddedBitPlaneDecoderPlaneParallel,
      coefficients: Seq[BigInt],
      blockIndex: Int,
      payloadBitCountDelta: Int = 0,
      highPadding: Boolean = false,
      itemCount: Int = 4
  ): Int = {
    val record = ZfpEmbeddedGolden.encode(coefficients)
    val declaredCount = record.payloadBitCount + payloadBitCountDelta
    val payload = if (highPadding)
      record.payload | (BigInt(1) << record.payloadBitCount)
    else
      record.payload

    dut.io.in.bits.tag.frameId.poke(182.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(itemCount.U)
    dut.io.in.bits.tag.lastBlock.poke((blockIndex == 99).B)
    dut.io.in.bits.precisionCode.poke(record.precisionCode.U)
    dut.io.in.bits.payloadBitCount.poke(declaredCount.U)
    dut.io.in.bits.payload.poke(payload.U)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    record.precisionCode
  }

  it should "match directed and random records in one cycle per plane" in {
    test(new ZfpEmbeddedBitPlaneDecoderPlaneParallel) { dut =>
      val random = new Random(0x51a7c0de)
      val directed = Seq(
        Seq.fill(4)(BigInt(0)),
        Seq(BigInt("80000000", 16), BigInt(0), BigInt(0), BigInt(0)),
        Seq(
          BigInt("80000000", 16), BigInt("40000000", 16),
          BigInt("20000000", 16), BigInt("10000000", 16)
        ),
        Seq(
          BigInt("ffffffff", 16), BigInt("aaaaaaaa", 16),
          BigInt("55555555", 16), BigInt(1)
        )
      )
      val randomRecords = Seq.fill(48)(
        Seq.fill(4)(BigInt(random.nextInt()) & Mask32)
      )

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      (directed ++ randomRecords).zipWithIndex.foreach {
        case (coefficients, index) =>
          val precisionCode = send(dut, coefficients, index)
          var cycles = 0
          while (!dut.io.out.valid.peek().litToBoolean && cycles < 40) {
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
            cycles += 1
          }
          assert(cycles == precisionCode + 1,
            s"record $index used $cycles cycles for ${precisionCode + 1} planes")

          dut.io.out.bits.tag.frameId.expect(182.U)
          dut.io.out.bits.tag.blockIndex.expect(index.U)
          dut.io.out.bits.precisionCode.expect(precisionCode.U)
          for (lane <- 0 until 4)
            dut.io.out.bits.coefficients(lane).expect(coefficients(lane).U)

          // A completed block is reserved until the downstream accepts it.
          dut.clock.step(2)
          dut.io.out.valid.expect(true.B)
          for (lane <- 0 until 4)
            dut.io.out.bits.coefficients(lane).expect(coefficients(lane).U)
          dut.io.out.ready.poke(true.B)
          dut.clock.step()
          dut.io.out.ready.poke(false.B)
      }
    }
  }

  it should "reject truncation extra bits high padding and invalid tags" in {
    test(new ZfpEmbeddedBitPlaneDecoderPlaneParallel) { dut =>
      val coefficients = Seq(
        BigInt("80000000", 16), BigInt("40000000", 16),
        BigInt("20000000", 16), BigInt("10000000", 16)
      )
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      val malformed = Seq(
        (-1, false, 4),
        (1, false, 4),
        (0, true, 4),
        (0, false, 0)
      )
      malformed.zipWithIndex.foreach {
        case ((countDelta, highPadding, itemCount), index) =>
          send(
            dut,
            coefficients,
            60 + index,
            payloadBitCountDelta = countDelta,
            highPadding = highPadding,
            itemCount = itemCount
          )
          var cycles = 0
          while (!dut.io.error.valid.peek().litToBoolean && cycles < 40) {
            dut.io.out.valid.expect(false.B)
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 40)
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          dut.clock.step()
          dut.io.error.valid.expect(false.B)
          dut.io.in.ready.expect(true.B)
      }
    }
  }
}
