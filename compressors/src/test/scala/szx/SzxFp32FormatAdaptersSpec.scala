/*
 * ReMoZ | szx | SzxFp32FormatAdaptersSpec
 *
 * - Map constant and nonconstant states with exact frame markers.
 * - Consume and report malformed precision summaries.
 */

package modularhwcomp.families.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Handshake, marker, mapping, and rejection tests for SZx format adapters. */
class SzxFp32FormatAdaptersSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SZx FP32 format adapters"

  private def defaultPrecision(
      dut: SzxFp32StateToMsbField
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(7.U)
    dut.io.in.bits.tag.blockIndex.poke(0.U)
    dut.io.in.bits.tag.itemCount.poke(128.U)
    dut.io.in.bits.tag.lastBlock.poke(false.B)
    dut.io.in.bits.constantBlock.poke(false.B)
    dut.io.in.bits.requiredBits.poke(17.U)
    dut.io.in.bits.storedMedianBits.poke("h3f800000".U)
    dut.io.in.bits.arithmeticExceptionFlags.poke(0.U)
    dut.io.in.bits.isValid.poke(true.B)
    dut.io.in.bits.status.poke(StreamStatus.Success)
  }

  private def defaultResidual(
      dut: SzxFp32LeadingToMsbField
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(7.U)
    dut.io.in.bits.tag.blockIndex.poke(2.U)
    dut.io.in.bits.tag.itemCount.poke(5.U)
    dut.io.in.bits.tag.lastBlock.poke(false.B)
    dut.io.in.bits.position.poke(0.U)
    dut.io.in.bits.requiredBytes.poke(3.U)
    dut.io.in.bits.leadingBytes.poke(1.U)
    dut.io.in.bits.transmittedBytes.poke(2.U)
    dut.io.in.bits.deltaBits.poke("h3f800000".U)
    dut.io.in.bits.truncatedWord.poke("h003f8000".U)
    dut.io.in.bits.arithmeticExceptionFlags.poke(0.U)
    dut.io.in.bits.isValid.poke(true.B)
    dut.io.in.bits.status.poke(StreamStatus.Success)
  }

  it should "map constant and nonconstant states with exact frame markers" in {
    test(new SzxFp32StateToMsbField(128)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      defaultPrecision(dut)

      dut.io.out.valid.expect(true.B)
      dut.io.in.ready.expect(false.B)
      dut.io.out.bits.value.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.clock.step(2)
      dut.io.out.bits.value.expect(1.U)

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      defaultPrecision(dut)
      dut.io.in.bits.tag.blockIndex.poke(3.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.constantBlock.poke(true.B)
      dut.io.in.bits.requiredBits.poke(0.U)
      dut.io.out.bits.value.expect(0.U)
      dut.io.out.bits.frameStart.expect(false.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "consume and report malformed precision summaries" in {
    test(new SzxFp32StateToMsbField(128)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      defaultPrecision(dut)
      dut.io.in.bits.requiredBits.poke(8.U)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      defaultPrecision(dut)
      dut.io.in.bits.isValid.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
    }
  }

  it should "map leading counts and derive block-local markers" in {
    test(new SzxFp32LeadingToMsbField(128)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      defaultResidual(dut)

      dut.io.out.valid.expect(true.B)
      dut.io.in.ready.expect(false.B)
      dut.io.out.bits.value.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.clock.step(2)
      dut.io.out.bits.value.expect(1.U)

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      defaultResidual(dut)
      dut.io.in.bits.position.poke(4.U)
      dut.io.in.bits.leadingBytes.poke(3.U)
      dut.io.in.bits.transmittedBytes.poke(0.U)
      dut.io.out.bits.value.expect(3.U)
      dut.io.out.bits.frameStart.expect(false.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "consume and report inconsistent residual symbols" in {
    test(new SzxFp32LeadingToMsbField(128)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      defaultResidual(dut)
      dut.io.in.bits.transmittedBytes.poke(1.U)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      defaultResidual(dut)
      dut.io.in.bits.position.poke(5.U)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
    }
  }

  it should "accept public capacity bounds and reject others" in {
    test(new SzxFp32StateToMsbField(1)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
    }
    test(new SzxFp32LeadingToMsbField(4096)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
    }
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32StateToMsbField(0)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32LeadingToMsbField(4097)) { _ => () }
    }
  }
}
