/*
 * ReMoZ | szx | SzxFp32PrecisionSelectorSpec
 *
 * - Select constant and ordinary nonconstant blocks exactly.
 * - Match exact subnormal promotion and the upstream median discard.
 */

package modularhwcomp.families.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Directed reciprocal checks for the upstream SZx precision rules. */
class SzxFp32PrecisionSelectorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32PrecisionSelector"

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)

  private def configure(
      dut: SzxFp32PrecisionSelector,
      frameId: Int,
      bound: BigInt
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.errorBoundBits.poke(bound.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def offer(
      dut: SzxFp32PrecisionSelector,
      frameId: Int,
      radius: BigInt,
      median: BigInt,
      lastBlock: Boolean,
      valid: Boolean = true,
      minimum: BigInt = bits(-8.0f),
      maximum: BigInt = bits(8.0f)
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(frameId.U)
    dut.io.in.bits.tag.blockIndex.poke(4.U)
    dut.io.in.bits.tag.itemCount.poke(17.U)
    dut.io.in.bits.tag.lastBlock.poke(lastBlock.B)
    dut.io.in.bits.minBits.poke(minimum.U)
    dut.io.in.bits.maxBits.poke(maximum.U)
    dut.io.in.bits.radiusBits.poke(radius.U)
    dut.io.in.bits.medianBits.poke(median.U)
    dut.io.in.bits.arithmeticExceptionFlags.poke(3.U)
    dut.io.in.bits.isValid.poke(valid.B)
    dut.io.in.bits.status.poke(StreamStatus.Success)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def awaitOutput(
      dut: SzxFp32PrecisionSelector,
      limit: Int = 30
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "SZx precision selector timed out")
  }

  it should "select constant and ordinary nonconstant blocks exactly" in {
    test(new SzxFp32PrecisionSelector(128)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      configure(dut, 9, bits(1.0f))
      offer(dut, 9, bits(0.5f), bits(3.0f), lastBlock = false,
        minimum = bits(2.5f), maximum = bits(3.5f))
      awaitOutput(dut)
      dut.io.out.bits.constantBlock.expect(true.B)
      dut.io.out.bits.requiredBits.expect(0.U)
      dut.io.out.bits.storedMedianBits.expect(bits(3.0f).U)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.status.expect(StreamStatus.Success)
      dut.clock.step()

      offer(dut, 9, bits(8.0f), bits(-2.0f), lastBlock = true)
      awaitOutput(dut)
      dut.io.out.bits.constantBlock.expect(false.B)
      dut.io.out.bits.requiredBits.expect(13.U)
      dut.io.out.bits.storedMedianBits.expect(bits(-2.0f).U)
      dut.io.out.bits.arithmeticExceptionFlags.expect(3.U)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "match exact subnormal promotion and the upstream median discard" in {
    test(new SzxFp32PrecisionSelector(128)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      val minimumSubnormal = BigInt(1)
      configure(dut, 12, minimumSubnormal)
      offer(dut, 12, bits(1.0f), bits(7.0f), lastBlock = true)
      awaitOutput(dut)
      dut.io.out.bits.constantBlock.expect(false.B)
      dut.io.out.bits.requiredBits.expect(32.U)
      dut.io.out.bits.storedMedianBits.expect(0.U)

      val heldRequired = dut.io.out.bits.requiredBits.peek().litValue
      val heldMedian = dut.io.out.bits.storedMedianBits.peek().litValue
      dut.clock.step(4)
      dut.io.out.bits.requiredBits.expect(heldRequired.U)
      dut.io.out.bits.storedMedianBits.expect(heldMedian.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject invalid configuration without admitting a block" in {
    test(new SzxFp32PrecisionSelector(128)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.errorBoundBits.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfgError.valid.expect(true.B)
      dut.io.cfgError.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.in.ready.expect(false.B)
    }
  }

  it should "reject the rounded constant-mode one-subnormal bound excess" in {
    test(new SzxFp32PrecisionSelector(128)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      val bound = BigInt("3a83126f", 16)
      configure(dut, 21, bound)
      offer(
        dut,
        frameId = 21,
        radius = bound,
        median = bound,
        lastBlock = true,
        minimum = BigInt("80000001", 16),
        maximum = BigInt("3b03126f", 16))
      awaitOutput(dut, limit = 80)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.out.bits.status.expect(StreamStatus.ErrorBoundViolation)
      // Failure records retain the accepted block identity so a parent can
      // release the corresponding durable raw artifact.
      dut.io.out.bits.tag.frameId.expect(21.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "return an identity-bearing invalid record for a mismatched frame" in {
    test(new SzxFp32PrecisionSelector(128)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      configure(dut, 3, bits(0.25f))
      offer(dut, 4, bits(1.0f), bits(0.0f), lastBlock = true)
      awaitOutput(dut)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.out.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.out.bits.tag.frameId.expect(4.U)
      dut.io.out.bits.requiredBits.expect(0.U)
      dut.io.out.bits.storedMedianBits.expect(0.U)
    }
  }

  it should "reject a nonpositive block capacity" in {
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32PrecisionSelector(0)) { _ => () }
    }
  }
}
