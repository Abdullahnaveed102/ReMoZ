/*
 * ReMoZ | adapters | PositiveBinary32Binary64Spec
 *
 * - Widen positive normal and subnormal binary32 values exactly.
 * - Accept only exact positive nonzero binary32 values on narrowing.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private final class PositiveBinary32Binary64PairHarness extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(32.W))
    val encoded = Output(UInt(64.W))
    val encoderValid = Output(Bool())
    val decoded = Output(UInt(32.W))
    val decoderValid = Output(Bool())
  })
  private val encoder = Module(new PositiveBinary32ToBinary64Exact)
  private val decoder = Module(new PositiveBinary64ToBinary32Exact)
  encoder.io.in := io.in
  decoder.io.in := encoder.io.out
  io.encoded := encoder.io.out
  io.encoderValid := encoder.io.valid
  io.decoded := decoder.io.out
  io.decoderValid := decoder.io.valid
}

/** Locks exact positive binary32/binary64 metadata conversion boundaries. */
class PositiveBinary32Binary64Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the positive binary32/binary64 exact conversion pair"

  private def doubleBitsFromFloatBits(bits: Long): BigInt = {
    val value = java.lang.Float.intBitsToFloat(bits.toInt)
    BigInt(java.lang.Double.doubleToRawLongBits(value.toDouble)) &
      BigInt("ffffffffffffffff", 16)
  }

  private def acceptedBinary32(bits: Long): Boolean =
    (bits & 0x80000000L) == 0L &&
      ((bits >>> 23) & 0xffL) != 0xffL &&
      (bits & 0x7fffffffL) != 0L

  it should "widen positive normal and subnormal binary32 values exactly" in {
    test(new PositiveBinary32ToBinary64Exact) { dut =>
      val boundaries = Vector(
        0x00000001L, 0x00000002L, 0x003fffffL, 0x00400000L,
        0x007fffffL, 0x00800000L, 0x00800001L, 0x3f000000L,
        0x3f800000L, 0x3f800001L, 0x7f000000L, 0x7f7fffffL,
        0x00000000L, 0x80000000L, 0xbf800000L, 0x7f800000L,
        0xff800000L, 0x7fc12345L
      )
      val random = new Random(0x5033323634L)
      val values = boundaries ++ Vector.fill(5000)(
        random.nextInt().toLong & 0xffffffffL)
      values.foreach { bits =>
        dut.io.in.poke(bits.U)
        val accepted = acceptedBinary32(bits)
        dut.io.valid.expect(accepted.B)
        if (accepted)
          dut.io.out.expect(doubleBitsFromFloatBits(bits).U)
        else
          dut.io.out.expect(0.U)
      }
    }
  }

  it should "accept only exact positive nonzero binary32 values on narrowing" in {
    test(new PositiveBinary64ToBinary32Exact) { dut =>
      val valid32 = Vector(
        0x00000001L, 0x00000003L, 0x003fffffL, 0x007fffffL,
        0x00800000L, 0x3f800000L, 0x3f800001L, 0x7f7fffffL)
      valid32.foreach { bits =>
        dut.io.in.poke(doubleBitsFromFloatBits(bits).U)
        dut.io.valid.expect(true.B)
        dut.io.out.expect(bits.U)
      }

      val rejected = Vector(
        BigInt("0000000000000000", 16), // +0
        BigInt("8000000000000000", 16), // -0
        BigInt("3ff0000000000001", 16), // 1 + 2^-52, requires rounding
        BigInt("3fb999999999999a", 16), // exact binary64 encoding of 0.1
        BigInt("0000000000000001", 16), // minimum binary64 subnormal
        BigInt("3690000000000000", 16), // 2^-150, half minimum binary32 subnormal
        BigInt("47f0000000000000", 16), // 2^128, binary32 overflow
        BigInt("7ff0000000000000", 16),
        BigInt("fff0000000000000", 16),
        BigInt("7ff8000000000001", 16)
      )
      rejected.foreach { bits =>
        dut.io.in.poke(bits.U)
        dut.io.valid.expect(false.B)
        dut.io.out.expect(0.U)
      }
    }
  }

  it should "round trip representative and randomized accepted patterns" in {
    test(new PositiveBinary32Binary64PairHarness) { dut =>
      val random = new Random(0x424633324236344cL)
      val directed = Vector(
        0x00000001L, 0x00000002L, 0x007fffffL, 0x00800000L,
        0x3f000000L, 0x3f800000L, 0x40000000L, 0x7f7fffffL)
      val randomAccepted = Iterator.continually(
        random.nextInt().toLong & 0x7fffffffL)
        .filter(acceptedBinary32).take(5000).toVector
      (directed ++ randomAccepted).foreach { bits =>
        dut.io.in.poke(bits.U)
        dut.io.encoderValid.expect(true.B)
        dut.io.decoderValid.expect(true.B)
        dut.io.encoded.expect(doubleBitsFromFloatBits(bits).U)
        dut.io.decoded.expect(bits.U)
      }
    }
  }

  it should "change validity combinationally without stale accepted data" in {
    test(new PositiveBinary32Binary64PairHarness) { dut =>
      dut.io.in.poke(0x3f800000L.U)
      dut.io.encoderValid.expect(true.B)
      dut.io.decoderValid.expect(true.B)
      dut.io.decoded.expect(0x3f800000L.U)
      dut.io.in.poke(0x7fc12345L.U)
      dut.io.encoderValid.expect(false.B)
      dut.io.encoded.expect(0.U)
      dut.io.decoderValid.expect(false.B)
      dut.io.decoded.expect(0.U)
      dut.io.in.poke(0x00000001L.U)
      dut.io.encoderValid.expect(true.B)
      dut.io.decoderValid.expect(true.B)
      dut.io.decoded.expect(0x00000001L.U)
    }
  }
}
