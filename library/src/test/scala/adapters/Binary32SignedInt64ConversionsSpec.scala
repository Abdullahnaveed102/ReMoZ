/*
 * ReMoZ | adapters | Binary32SignedInt64ConversionsSpec
 *
 * - Round finite values to nearest with ties away from zero.
 * - Reject NaN infinity and signed-int64 overflow canonically.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import scala.util.Random

/** Directed exact-rounding and elastic-stall checks for signed FP32/Int64. */
class Binary32SignedInt64ConversionsSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Binary32ToSignedInt64Rna"

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def signedBits(value: Long): BigInt =
    BigInt(value) & ((BigInt(1) << 64) - 1)

  it should "round finite values to nearest with ties away from zero" in {
    val cases = Seq(
      0.0F -> 0L,
      -0.0F -> 0L,
      0.499F -> 0L,
      -0.499F -> 0L,
      0.5F -> 1L,
      -0.5F -> -1L,
      1.5F -> 2L,
      -1.5F -> -2L,
      2.5F -> 3L,
      -2.5F -> -3L,
      123456.25F -> 123456L,
      -123456.75F -> -123457L)
    test(new Binary32ToSignedInt64Rna) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      cases.foreach { case (input, expected) =>
        dut.io.in.bits.storedBits.poke(bits(input).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.clock.step()
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.valueBits.expect(signedBits(expected).U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
    }
  }

  it should "reject NaN infinity and signed-int64 overflow canonically" in {
    val rejected = Seq(
      BigInt("7fc12345", 16),
      BigInt("7f800000", 16),
      BigInt("ff800000", 16),
      bits(java.lang.Float.MAX_VALUE))
    test(new Binary32ToSignedInt64Rna) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      rejected.foreach { input =>
        dut.io.in.bits.storedBits.poke(input.U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.clock.step()
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.valueBits.expect(0.U)
        dut.io.out.bits.isValid.expect(false.B)
        dut.io.out.bits.inexact.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "retain a complete result while stalled" in {
    test(new Binary32ToSignedInt64Rna) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.storedBits.poke(bits(-2.5F).U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      for (_ <- 0 until 5) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.valueBits.expect(signedBits(-3L).U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  behavior of "SignedInt64ToBinary32Rne"

  private def waitForSignedResult(
      dut: SignedInt64ToBinary32Rne,
      limit: Int = 12): Unit = {
    var waited = 0
    while (!dut.io.out.valid.peek().litToBoolean && waited < limit) {
      dut.clock.step()
      waited += 1
    }
    assert(dut.io.out.valid.peek().litToBoolean, "converter timed out")
  }

  it should "match host nearest-even conversion for the complete int64 range" in {
    val cases = Seq(
      0L, 1L, -1L, 16777215L, 16777216L, 16777217L,
      Int.MaxValue.toLong, Int.MinValue.toLong, Long.MaxValue, Long.MinValue)
    test(new SignedInt64ToBinary32Rne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      cases.foreach { input =>
        dut.io.in.bits.valueBits.poke(signedBits(input).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        waitForSignedResult(dut)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect(bits(input.toFloat).U)
        dut.clock.step()
      }
    }
  }

  it should "accept one randomized int64 per cycle and preserve order" in {
    val random = new Random(0x5eed1234L)
    val inputs = Seq.fill(512)(random.nextLong()) ++ Seq(
      0L, 1L, -1L, Long.MinValue, Long.MaxValue)
    val expected = inputs.map(value => bits(value.toFloat))
    test(new SignedInt64ToBinary32Rne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var received = Vector.empty[BigInt]

      inputs.foreach { input =>
        if (dut.io.out.valid.peek().litToBoolean) {
          received :+= dut.io.out.bits.storedBits.peek().litValue
        }
        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.valueBits.poke(signedBits(input).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
      }

      dut.io.in.valid.poke(false.B)
      var drainCycles = 0
      while (received.length < expected.length && drainCycles < 16) {
        if (dut.io.out.valid.peek().litToBoolean) {
          received :+= dut.io.out.bits.storedBits.peek().litValue
        }
        dut.clock.step()
        drainCycles += 1
      }
      assert(received == expected)
    }
  }

  it should "retain a converted binary32 result while stalled" in {
    test(new SignedInt64ToBinary32Rne) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.valueBits.poke(signedBits(Long.MaxValue).U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      waitForSignedResult(dut)
      for (_ <- 0 until 5) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect(bits(Long.MaxValue.toFloat).U)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
