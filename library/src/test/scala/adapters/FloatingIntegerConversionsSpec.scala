/*
 * ReMoZ | adapters | FloatingIntegerConversionsSpec
 *
 * - Widen every selected finite class exactly and reject nonfinite words.
 * - Truncate both signs toward zero and reject invalid conversions.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Numeric and invalid-domain checks for reusable SZp conversion primitives. */
class FloatingIntegerConversionsSpec
    extends AnyFlatSpec with ChiselScalatestTester {

  private val Mask64 = (BigInt(1) << 64) - 1
  private def doubleBits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) & Mask64
  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value)) & 0xffffffffL

  behavior of "Binary32FiniteToBinary64"

  it should "widen every selected finite class exactly and reject nonfinite words" in {
    test(new Binary32FiniteToBinary64) { dut =>
      dut.io.out.ready.poke(true.B)
      val words = Seq(
        0x00000000L, 0x80000000L, 0x00000001L, 0x007fffffL,
        0x00800000L, 0x3dcccccdL, 0xbfa00000L, 0x7f7fffffL
      )
      words.foreach { word =>
        dut.io.in.bits.storedBits.poke(BigInt(word).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.isValid.expect(true.B)
        val value = java.lang.Float.intBitsToFloat(word.toInt).toDouble
        dut.io.out.bits.storedBits.expect(doubleBits(value).U)
        dut.clock.step()
      }
      Seq(0x7f800000L, 0xff800000L, 0x7fc00000L).foreach { word =>
        dut.io.in.bits.storedBits.poke(BigInt(word).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.bits.isValid.expect(false.B)
        dut.io.out.bits.storedBits.expect(0.U)
        dut.clock.step()
      }
    }
  }

  behavior of "Binary64ToSignedInt32TowardZero"

  it should "truncate both signs toward zero and reject invalid conversions" in {
    test(new Binary64ToSignedInt32TowardZero) { dut =>
      dut.io.out.ready.poke(true.B)
      def awaitResult(): Unit = {
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean) {
          assert(cycles < 8, "conversion did not complete within eight cycles")
          dut.clock.step()
          cycles += 1
        }
      }
      val valid = Seq(
        0.0, -0.0, 0.999, -0.999, 1.999, -1.999,
        2147483647.0, 2147483647.999, -2147483648.0, -2147483648.5,
        0.1f.toDouble * (1.0 / 0.001f.toDouble),
        -1.25f.toDouble * (1.0 / 0.001f.toDouble)
      )
      valid.foreach { value =>
        dut.io.in.bits.storedBits.poke(doubleBits(value).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        awaitResult()
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.valueBits.expect(
          (BigInt(value.toInt) & 0xffffffffL).U)
        dut.io.out.bits.inexact.expect((value != value.toInt.toDouble).B)
        dut.clock.step()
      }
      Seq(Double.PositiveInfinity, Double.NaN, 2147483648.0,
        -2147483649.0).foreach { value =>
        dut.io.in.bits.storedBits.poke(doubleBits(value).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        awaitResult()
        dut.io.out.bits.isValid.expect(false.B)
        dut.io.out.bits.valueBits.expect(0.U)
        dut.clock.step()
      }
    }
  }

  behavior of "Binary64ToSignedInt32TowardZeroSingleStage"

  it should "match the checked truncation contract over deterministic random words" in {
    test(new Binary64ToSignedInt32TowardZeroSingleStage) { dut =>
      dut.io.out.ready.poke(true.B)
      val directed = Seq(
        0.0, -0.0, 0.999, -0.999, 1.999, -1.999,
        2147483647.0, 2147483647.999, 2147483648.0,
        -2147483648.0, -2147483648.5, -2147483648.9999995,
        -2147483649.0, Double.PositiveInfinity, Double.NegativeInfinity,
        Double.NaN)
        .map(java.lang.Double.doubleToRawLongBits)
      val random = new scala.util.Random(0x5a503634L)
      val words = directed ++ Vector.fill(2048)(random.nextLong())

      words.foreach { raw =>
        val bits = BigInt(raw) & Mask64
        val value = java.lang.Double.longBitsToDouble(raw)
        val valid = java.lang.Double.isFinite(value) &&
          value < 2147483648.0 && value > -2147483649.0
        val truncated = if (valid) value.toLong.toInt else 0
        val inexact = valid && value != truncated.toDouble

        dut.io.in.bits.storedBits.poke(bits.U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.isValid.expect(valid.B)
        dut.io.out.bits.valueBits.expect(
          (BigInt(truncated) & 0xffffffffL).U)
        dut.io.out.bits.inexact.expect(inexact.B)
      }
    }
  }

  behavior of "SignedInt32ToBinary32Rne"

  it should "match host nearest-even int32 to binary32 conversion" in {
    test(new SignedInt32ToBinary32Rne) { dut =>
      dut.io.out.ready.poke(true.B)
      Seq(0, 1, -1, 16777215, 16777217, -16777217,
        Int.MaxValue, Int.MinValue).foreach { value =>
        dut.io.in.bits.valueBits.poke((BigInt(value) & 0xffffffffL).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect(floatBits(value.toFloat).U)
        dut.clock.step()
      }
    }
  }
}
