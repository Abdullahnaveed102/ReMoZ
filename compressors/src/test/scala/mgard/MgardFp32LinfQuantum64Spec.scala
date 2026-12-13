/*
 * ReMoZ | mgard | MgardFp32LinfQuantum64Spec
 *
 * - Derive the exact official MGARD quantum.
 * - Reject invalid tolerances and a quantum rounded to zero.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Official-vector, invalid-domain, underflow, and stall checks. */
class MgardFp32LinfQuantum64Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  behavior of "MgardFp32LinfQuantum64"

  it should "derive the exact official MGARD quantum" in {
    test(new MgardFp32LinfQuantum64) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.toleranceBits.poke(bits(0.001F).U)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var wait = 0
      while (!dut.io.out.valid.peek().litToBoolean && wait < 128) {
        dut.clock.step()
        wait += 1
      }
      assert(wait < 128, "MGARD quantum divider timed out")
      dut.io.out.bits.quantumBits.expect(BigInt("3895cbed", 16).U)
      dut.io.out.bits.isValid.expect(true.B)
      dut.clock.step()
    }
  }

  it should "reject invalid tolerances and a quantum rounded to zero" in {
    val rejected = Seq(
      BigInt(0),
      BigInt("80000000", 16),
      bits(-0.001F),
      BigInt("7f800000", 16),
      BigInt("7fc12345", 16),
      BigInt("7f7fffff", 16), // upstream 2*tolerance overflows
      BigInt(1)) // minimum positive subnormal eventually rounds to zero
    test(new MgardFp32LinfQuantum64) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      rejected.foreach { tolerance =>
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.toleranceBits.poke(tolerance.U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        var wait = 0
        while (!dut.io.out.valid.peek().litToBoolean && wait < 128) {
          dut.clock.step()
          wait += 1
        }
        assert(wait < 128, "invalid tolerance response timed out")
        dut.io.out.bits.quantumBits.expect(0.U)
        dut.io.out.bits.isValid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "retain the complete result while the consumer stalls" in {
    test(new MgardFp32LinfQuantum64) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.toleranceBits.poke(bits(0.001F).U)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var wait = 0
      while (!dut.io.out.valid.peek().litToBoolean && wait < 128) {
        dut.clock.step()
        wait += 1
      }
      assert(wait < 128, "stalled MGARD quantum result timed out")
      for (_ <- 0 until 5) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.quantumBits.expect(BigInt("3895cbed", 16).U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
