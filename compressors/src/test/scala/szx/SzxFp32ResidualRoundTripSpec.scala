/*
 * ReMoZ | szx | SzxFp32ResidualRoundTripSpec
 *
 * - Match upstream full-precision arithmetic including signed zero.
 * - Retain the reconstructed result under backpressure.
 */

package modularhwcomp.families.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Connected compressor/bridge/inverse checks for the genuine SZx residual path. */
class SzxFp32ResidualRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32ResidualRoundTrip"

  private def bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)

  private def configure(
      dut: SzxFp32ResidualRoundTrip,
      count: Int,
      requiredBits: Int,
      median: BigInt
  ): Unit = {
    dut.io.cfg.bits.tag.frameId.poke(29.U)
    dut.io.cfg.bits.tag.blockIndex.poke(4.U)
    dut.io.cfg.bits.tag.itemCount.poke(count.U)
    dut.io.cfg.bits.tag.lastBlock.poke(true.B)
    dut.io.cfg.bits.requiredBits.poke(requiredBits.U)
    dut.io.cfg.bits.storedMedianBits.poke(median.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def offer(
      dut: SzxFp32ResidualRoundTrip,
      count: Int,
      position: Int,
      sample: BigInt
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(29.U)
    dut.io.in.bits.tag.blockIndex.poke(4.U)
    dut.io.in.bits.tag.itemCount.poke(count.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    dut.io.in.bits.position.poke(position.U)
    dut.io.in.bits.storedBits.poke(sample.U)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def awaitOutput(
      dut: SzxFp32ResidualRoundTrip,
      limit: Int = 200
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "connected SZx residual path timed out")
  }

  it should "match upstream full-precision arithmetic including signed zero" in {
    test(new SzxFp32ResidualRoundTrip(128)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      val cases = Vector(
        bits(0.0f) -> bits(0.0f),
        bits(-0.0f) -> bits(0.0f),
        bits(1.0f) -> bits(1.0f),
        bits(1.5f) -> bits(1.5f),
        bits(-2.25f) -> bits(-2.25f),
        bits(65536.5f) -> bits(65536.5f),
        bits(-17.75f) -> bits(-17.75f)
      )
      configure(dut, cases.length, 32, bits(0.0f))

      cases.zipWithIndex.foreach {
        case ((sample, expected), position) =>
        offer(dut, cases.length, position, sample)
        awaitOutput(dut)
        dut.io.out.bits.position.expect(position.U)
        dut.io.out.bits.storedBits.expect(expected.U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.status.expect(StreamStatus.Success)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "retain the reconstructed result under backpressure" in {
    test(new SzxFp32ResidualRoundTrip(16)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      configure(dut, 1, 32, bits(0.0f))
      offer(dut, 1, 0, bits(9.5f))
      awaitOutput(dut)
      dut.io.out.bits.storedBits.expect(bits(9.5f).U)
      dut.clock.step(5)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(bits(9.5f).U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject unsupported capacities" in {
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32ResidualRoundTrip(0)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32ResidualRoundTrip(4097)) { _ => () }
    }
  }
}
