/*
 * ReMoZ | szx | SzxFp32BlockedStreamSerializerSpec
 *
 * - Emit the exact all-constant upstream profile stream.
 * - Order state constant and nonconstant sections exactly.
 */

package modularhwcomp.formats.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Exact upstream byte-layout and transaction tests for the SZx serializer. */
class SzxFp32BlockedStreamSerializerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32BlockedStreamSerializer"

  private def initialize(
      dut: SzxFp32BlockedStreamSerializer
  ): Unit = {
    dut.io.abort.valid.poke(false.B)
    dut.io.abort.bits.poke(StreamStatus.Success)
    dut.io.cfg.valid.poke(false.B)
    dut.io.block.valid.poke(false.B)
    dut.io.residual.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def configure(
      dut: SzxFp32BlockedStreamSerializer,
      sampleCount: Int
  ): Unit = {
    dut.io.cfg.bits.contractVersion.poke(1.U)
    dut.io.cfg.bits.frameId.poke(37.U)
    dut.io.cfg.bits.inputCountKnown.poke(false.B)
    dut.io.cfg.bits.inputItemCount.poke(0.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(sampleCount.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def pushBlock(
      dut: SzxFp32BlockedStreamSerializer,
      index: Int,
      count: Int,
      last: Boolean,
      constant: Boolean,
      requiredBits: Int,
      median: Long
  ): Unit = {
    dut.io.block.bits.tag.frameId.poke(37.U)
    dut.io.block.bits.tag.blockIndex.poke(index.U)
    dut.io.block.bits.tag.itemCount.poke(count.U)
    dut.io.block.bits.tag.lastBlock.poke(last.B)
    dut.io.block.bits.constantBlock.poke(constant.B)
    dut.io.block.bits.requiredBits.poke(requiredBits.U)
    dut.io.block.bits.storedMedianBits.poke(
      BigInt(median & 0xffffffffL).U)
    dut.io.block.bits.arithmeticExceptionFlags.poke(0.U)
    dut.io.block.bits.isValid.poke(true.B)
    dut.io.block.bits.status.poke(StreamStatus.Success)
    dut.io.block.valid.poke(true.B)
    while (!dut.io.block.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.block.valid.poke(false.B)
  }

  private def pushResidual(
      dut: SzxFp32BlockedStreamSerializer,
      block: Int,
      count: Int,
      position: Int,
      requiredBytes: Int,
      leading: Int,
      transmitted: Int,
      bytes: Long
  ): Unit = {
    dut.io.residual.bits.tag.frameId.poke(37.U)
    dut.io.residual.bits.tag.blockIndex.poke(block.U)
    dut.io.residual.bits.tag.itemCount.poke(count.U)
    dut.io.residual.bits.tag.lastBlock.poke(true.B)
    dut.io.residual.bits.position.poke(position.U)
    dut.io.residual.bits.requiredBytes.poke(requiredBytes.U)
    dut.io.residual.bits.leadingBytes.poke(leading.U)
    dut.io.residual.bits.transmittedBytes.poke(transmitted.U)
    dut.io.residual.bits.residualBytes.poke(
      BigInt(bytes & 0xffffffffL).U)
    dut.io.residual.valid.poke(true.B)
    while (!dut.io.residual.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.residual.valid.poke(false.B)
  }

  private def collect(
      dut: SzxFp32BlockedStreamSerializer,
      limit: Int = 20000
  ): Vector[Int] = {
    val bytes = ArrayBuffer.empty[Int]
    var cycles = 0
    var complete = false
    while (!complete && cycles < limit) {
      val ready = cycles % 5 != 1
      dut.io.out.ready.poke(ready.B)
      if (ready && dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(bytes.isEmpty.B)
        bytes += dut.io.out.bits.data.peek().litValue.toInt
        complete = dut.io.out.bits.frameEnd.peek().litToBoolean
      }
      dut.clock.step()
      cycles += 1
    }
    assert(complete, "SZx serializer did not terminate its byte frame")
    bytes.toVector
  }

  private def finish(
      dut: SzxFp32BlockedStreamSerializer,
      expectedBytes: Int,
      expectedBlocks: Int
  ): Unit = {
    var cycles = 0
    while (!dut.io.result.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20, "SZx serializer result timed out")
    dut.io.result.bits.status.expect(StreamStatus.Success)
    dut.io.result.bits.outputBytes(0).expect(expectedBytes.U)
    dut.io.result.bits.blockCount.expect(expectedBlocks.U)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
  }

  it should "emit the exact all-constant upstream profile stream" in {
    test(new SzxFp32BlockedStreamSerializer(4096)) { dut =>
      initialize(dut)
      configure(dut, 3)
      pushBlock(dut, 0, 3, last = true, constant = true,
        requiredBits = 0, median = 0x3f800000L)

      val expected = Vector(
        1, 1, 1, 0, 128,
        0, 0, 0, 0, 0, 0, 0, 1,
        0x00,
        0x3f, 0x80, 0x00, 0x00
      )
      val observed = collect(dut)
      assert(observed == expected)
      finish(dut, expected.length, 1)
    }
  }

  it should "order state constant and nonconstant sections exactly" in {
    test(new SzxFp32BlockedStreamSerializer(4096)) { dut =>
      initialize(dut)
      configure(dut, 129)
      pushBlock(dut, 0, 128, last = false, constant = true,
        requiredBits = 0, median = 0x3f800000L)
      pushBlock(dut, 1, 1, last = true, constant = false,
        requiredBits = 16, median = 0x40000000L)
      pushResidual(dut, block = 1, count = 1, position = 0,
        requiredBytes = 2, leading = 0, transmitted = 2,
        bytes = 0x0000c3d4L)

      val expected = Vector(
        1, 1, 1, 0, 128,
        0, 0, 0, 0, 0, 0, 0, 1,
        0x40,
        0x3f, 0x80, 0x00, 0x00,
        16, 0x40, 0x00, 0x00, 0x00,
        0x00,
        0xd4, 0xc3
      )
      val observed = collect(dut)
      assert(observed == expected)
      finish(dut, expected.length, 2)
    }
  }

  it should "reject malformed residual records before exposing bytes" in {
    test(new SzxFp32BlockedStreamSerializer(128)) { dut =>
      initialize(dut)
      configure(dut, 1)
      pushBlock(dut, 0, 1, last = true, constant = false,
        requiredBits = 16, median = 0L)
      pushResidual(dut, 0, 1, 0, 2, 0, 1, 0x44L)
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 10) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 10, "malformed serializer result timed out")
      dut.io.out.valid.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.result.bits.outputBytes(0).expect(0.U)
      dut.clock.step(4)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.result.bits.outputBytes(0).expect(0.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, 1)
      pushBlock(dut, 0, 1, last = true, constant = true,
        requiredBits = 0, median = 0x3f800000L)
      val expected = Vector(
        1, 1, 1, 0, 128,
        0, 0, 0, 0, 0, 0, 0, 1,
        0x00,
        0x3f, 0x80, 0x00, 0x00)
      assert(collect(dut) == expected)
      finish(dut, expected.length, 1)
    }
  }

  it should "terminate a buffered frame with the parent abort status" in {
    test(new SzxFp32BlockedStreamSerializer(128)) { dut =>
      initialize(dut)
      configure(dut, 2)
      dut.io.abort.bits.poke(StreamStatus.ErrorBoundViolation)
      dut.io.abort.valid.poke(true.B)
      dut.clock.step()
      dut.io.abort.valid.poke(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.ErrorBoundViolation)
      dut.io.result.bits.outputBytes(0).expect(0.U)
      // The terminal result is a real ready/valid transaction: hold it under
      // backpressure, retire it once, and prove the serializer is reusable.
      dut.clock.step(4)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.ErrorBoundViolation)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, 1)
      pushBlock(dut, 0, 1, last = true, constant = true,
        requiredBits = 0, median = 0x3f800000L)
      val expected = Vector(
        1, 1, 1, 0, 128,
        0, 0, 0, 0, 0, 0, 0, 1,
        0x00,
        0x3f, 0x80, 0x00, 0x00)
      assert(collect(dut) == expected)
      finish(dut, expected.length, 1)
    }
  }

  it should "reject unsupported public capacities" in {
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32BlockedStreamSerializer(127)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32BlockedStreamSerializer(4097)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32BlockedStreamSerializer(129)) { _ => () }
    }
  }
}
