/*
 * ReMoZ | zfp | ZfpEmbeddedBitPlaneEncoderSpec
 *
 * - Match payload records extracted from the local C core.
 * - Match an independent model and exercise the exact 131-bit bound.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.{ZfpCoefficientGolden, ZfpEmbeddedGolden}
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private object ZfpEmbeddedBitPlaneEncoderSpec {
  final case class Golden(
      coefficients: Seq[BigInt], precisionCode: Int,
      payloadBitCount: Int, payload: BigInt
  )
}

/** Locks C-produced payloads and randomized independent-model agreement. */
class ZfpEmbeddedBitPlaneEncoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpEmbeddedBitPlaneEncoder"

  import ZfpEmbeddedBitPlaneEncoderSpec.Golden

  private val cVectors = Seq(
    Golden(Seq(0, 0, 0, 0), 0, 1, BigInt(0)),
    Golden(Seq(BigInt("80000000", 16), 0, 0, 0), 0, 3, BigInt(3)),
    Golden(Seq(0, 0, 0, BigInt("80000000", 16)), 0, 4, BigInt(1)),
    Golden(Seq(BigInt("40000000", 16), 0, 0, 0), 1, 4, BigInt(6)),
    Golden(
      Seq(BigInt("80000000", 16), BigInt("40000000", 16),
        BigInt("20000000", 16), BigInt("10000000", 16)),
      3, 16, BigInt("8633", 16)
    ),
    Golden(
      Seq(BigInt("f0000000", 16), BigInt("a0000000", 16),
        BigInt("50000000", 16), BigInt("10000000", 16)),
      3, 18, BigInt("34daf", 16)
    ),
    Golden(
      Seq(BigInt("ffffffff", 16), BigInt("aaaaaaaa", 16),
        BigInt("55555555", 16), BigInt(1)),
      31, 130,
      BigInt("34d4d4d4d4d4d4d4d4d4d4d4d4d4d4daf", 16)
    ),
    Golden(
      Seq(BigInt("80000001", 16), BigInt("40000002", 16),
        BigInt("20000004", 16), BigInt("10000008", 16)),
      31, 128,
      BigInt("12480000000000000000000000008633", 16)
    )
  )

  private def transact(
      dut: ZfpEmbeddedBitPlaneEncoder,
      coefficients: Seq[BigInt],
      blockIndex: Int,
      itemCount: Int,
      lastBlock: Boolean,
      outputStallCycles: Int
  ): (Int, BigInt) = {
    val expected = ZfpEmbeddedGolden.encode(coefficients)

    dut.io.in.bits.tag.frameId.poke(81.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(itemCount.U)
    dut.io.in.bits.tag.lastBlock.poke(lastBlock.B)
    for (lane <- 0 until 4)
      dut.io.in.bits.coefficients(lane).poke(coefficients(lane).U)
    dut.io.in.bits.precisionCode.poke(expected.precisionCode.U)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 40) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 40)

    dut.io.out.ready.poke(false.B)
    val heldPayload = dut.io.out.bits.payload.peek().litValue
    val heldCount = dut.io.out.bits.payloadBitCount.peek().litValue.toInt
    for (_ <- 0 until outputStallCycles) {
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.payload.expect(heldPayload.U)
      dut.io.out.bits.payloadBitCount.expect(heldCount.U)
      dut.clock.step()
    }

    dut.io.out.bits.tag.frameId.expect(81.U)
    dut.io.out.bits.tag.blockIndex.expect(blockIndex.U)
    dut.io.out.bits.tag.itemCount.expect(itemCount.U)
    dut.io.out.bits.tag.lastBlock.expect(lastBlock.B)
    dut.io.out.bits.precisionCode.expect(expected.precisionCode.U)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
    (heldCount, heldPayload)
  }

  it should "match payload records extracted from the local C core" in {
    test(new ZfpEmbeddedBitPlaneEncoder) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      cVectors.zipWithIndex.foreach { case (vector, index) =>
        val (count, payload) = transact(
          dut, vector.coefficients, index, index % 4 + 1,
          lastBlock = index == cVectors.size - 1, outputStallCycles = index % 3
        )
        assert(ZfpEmbeddedGolden.encode(vector.coefficients).precisionCode ==
          vector.precisionCode)
        assert(count == vector.payloadBitCount)
        assert(payload == vector.payload)
      }
    }
  }

  it should "match an independent model and exercise the exact 131-bit bound" in {
    test(new ZfpEmbeddedBitPlaneEncoder) { dut =>
      val random = new Random(0x5a17b17)
      val maximum = Seq(
        BigInt("80000001", 16), BigInt("80000000", 16),
        BigInt("80000000", 16), BigInt(0)
      )
      val inputs = maximum +: Seq.fill(128)(
        Seq.fill(4)(BigInt(random.nextInt()) & ZfpCoefficientGolden.Mask32)
      )

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      inputs.zipWithIndex.foreach { case (coefficients, index) =>
        val expected = ZfpEmbeddedGolden.encode(coefficients)
        val (count, payload) = transact(
          dut, coefficients, index, index % 4 + 1,
          lastBlock = index == inputs.size - 1,
          outputStallCycles = random.nextInt(4)
        )
        assert(count == expected.payloadBitCount)
        assert(payload == expected.payload)
        if (index == 0)
          assert(count == ZfpEmbeddedGolden.MaxPayloadBits)
      }
    }
  }
}
