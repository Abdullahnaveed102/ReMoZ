/*
 * ReMoZ | adapters | PositiveUInt32Binary64Spec
 *
 * - Encode every representative positive UInt32 exactly.
 * - Decode only positive integral binary64 values within UInt32.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Exposes both validity levels so tests cannot accidentally ignore gating. */
private class PositiveUInt32Binary64PairHarness extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(32.W))
    val encoded = Output(UInt(64.W))
    val encoderValid = Output(Bool())
    val decoded = Output(UInt(32.W))
    val decoderValid = Output(Bool())
  })

  private val encoder = Module(new PositiveUInt32ToBinary64)
  private val decoder = Module(new PositiveBinary64ToUInt32)
  encoder.io.in := io.in
  decoder.io.in := encoder.io.out
  io.encoded := encoder.io.out
  io.encoderValid := encoder.io.valid
  io.decoded := decoder.io.out
  io.decoderValid := decoder.io.valid
}

/** Locks exact integral binary64 conversion and rejection boundaries. */
class PositiveUInt32Binary64Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the positive UInt32/binary64 conversion pair"

  private def doubleBits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) &
      BigInt("ffffffffffffffff", 16)

  it should "encode every representative positive UInt32 exactly" in {
    test(new PositiveUInt32ToBinary64) { dut =>
      val boundaries = (0 until 32).flatMap { bit =>
        val power = BigInt(1) << bit
        Seq(power - 1, power, power + 1).filter(_ <= BigInt("ffffffff", 16))
      }
      val random = new Random(0x50333236L)
      val randomValues = Vector.fill(512)(
        BigInt(random.nextInt().toLong & 0xffffffffL)
      )
      val values = (Seq(BigInt(0), BigInt("ffffffff", 16)) ++
        boundaries ++ randomValues).distinct
      values.foreach { value =>
        dut.io.in.poke(value.U)
        dut.clock.step()
        dut.io.valid.expect((value != 0).B)
        if (value != 0) {
          dut.io.out.expect(doubleBits(value.toDouble).U)
        }
      }
    }
  }

  it should "decode only positive integral binary64 values within UInt32" in {
    test(new PositiveBinary64ToUInt32) { dut =>
      val valid = Seq(
        BigInt(1),
        BigInt(3),
        BigInt(65535),
        BigInt("ffffffff", 16)
      )
      valid.foreach { value =>
        dut.io.in.poke(doubleBits(value.toDouble).U)
        dut.clock.step()
        dut.io.valid.expect(true.B)
        dut.io.out.expect(value.U)
      }

      val rejected = Seq(
        0.0,
        -1.0,
        1.5,
        4294967296.0,
        Double.PositiveInfinity,
        Double.NaN
      )
      rejected.foreach { value =>
        dut.io.in.poke(doubleBits(value).U)
        dut.clock.step()
        dut.io.valid.expect(false.B)
      }
    }
  }

  it should "reject every important binary64 boundary outside the positive UInt32 domain" in {
    test(new PositiveBinary64ToUInt32) { dut =>
      val rejectedBits = Seq(
        BigInt("0000000000000000", 16), // +0
        BigInt("8000000000000000", 16), // -0
        BigInt("0000000000000001", 16), // minimum subnormal
        BigInt("0010000000000000", 16), // minimum normal
        doubleBits(0.5),
        doubleBits(-1.0),
        doubleBits(1.5),
        BigInt("3ff0000000000001", 16), // 1 + 2^-52
        doubleBits(2147483648.5),
        doubleBits(4294967296.0),
        doubleBits(Double.PositiveInfinity),
        doubleBits(Double.NegativeInfinity),
        BigInt("7ff0000000000001", 16), // signaling NaN payload
        BigInt("7ff8000000000001", 16), // quiet NaN payload
        BigInt("fff8000000000055", 16)  // signed NaN payload
      )
      rejectedBits.foreach { bits =>
        dut.io.in.poke(bits.U)
        dut.io.valid.expect(false.B)
      }

      val accepted = Seq(BigInt(1), BigInt(2), BigInt("ffffffff", 16))
      accepted.foreach { value =>
        dut.io.in.poke(doubleBits(value.toDouble).U)
        dut.io.valid.expect(true.B)
        dut.io.out.expect(value.U)
      }
    }
  }

  it should "change valid as a same-cycle level with no pulse or recovery state" in {
    test(new PositiveUInt32ToBinary64) { dut =>
      dut.io.in.poke(0.U)
      dut.io.valid.expect(false.B)
      dut.io.in.poke(7.U)
      dut.io.valid.expect(true.B)
      dut.io.out.expect(doubleBits(7.0).U)
      dut.io.in.poke(0.U)
      dut.io.valid.expect(false.B)
    }
    test(new PositiveBinary64ToUInt32) { dut =>
      dut.io.in.poke(doubleBits(1.5).U)
      dut.io.valid.expect(false.B)
      dut.io.in.poke(doubleBits(7.0).U)
      dut.io.valid.expect(true.B)
      dut.io.out.expect(7.U)
      dut.io.in.poke(BigInt("7ff8000000000001", 16).U)
      dut.io.valid.expect(false.B)
    }
  }

  it should "round-trip positive values only when both combinational valid levels are honored" in {
    test(new PositiveUInt32Binary64PairHarness) { dut =>
      val values = Seq(
        BigInt(1), BigInt(3), BigInt(65535),
        BigInt("80000000", 16), BigInt("ffffffff", 16)
      )
      values.foreach { value =>
        dut.io.in.poke(value.U)
        dut.io.encoderValid.expect(true.B)
        dut.io.decoderValid.expect(true.B)
        dut.io.encoded.expect(doubleBits(value.toDouble).U)
        dut.io.decoded.expect(value.U)
      }

      // Raw zero output aliases +1.0. This intentional counterexample proves
      // that a parent must gate the data edge with encoderValid.
      dut.io.in.poke(0.U)
      dut.io.encoderValid.expect(false.B)
      dut.io.encoded.expect(doubleBits(1.0).U)
      dut.io.decoderValid.expect(true.B)
      dut.io.decoded.expect(1.U)
    }
  }
}
