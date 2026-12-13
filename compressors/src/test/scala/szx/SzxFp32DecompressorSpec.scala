/*
 * ReMoZ | szx | SzxFp32DecompressorSpec
 *
 * - Expand an exact upstream constant block.
 * - Reconstruct an exact upstream nonconstant oracle vector.
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Whole-inverse checks against independent upstream SZx byte vectors. */
class SzxFp32DecompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32Decompressor"

  private def initialize(dut: SzxFp32Decompressor): Unit = {
    dut.clock.setTimeout(100000)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def configure(
      dut: SzxFp32Decompressor,
      samples: Int,
      inputBytes: Int
  ): Unit = {
    dut.io.cfg.bits.contractVersion.poke(1.U)
    dut.io.cfg.bits.frameId.poke(41.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(inputBytes.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(samples.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def pushBytes(
      dut: SzxFp32Decompressor,
      bytes: Vector[Int]
  ): Unit = bytes.indices.foreach { index =>
    dut.io.in.bits.data.poke(bytes(index).U)
    dut.io.in.bits.nBytes.poke(1.U)
    dut.io.in.bits.frameStart.poke((index == 0).B)
    dut.io.in.bits.frameEnd.poke((index + 1 == bytes.length).B)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def collect(
      dut: SzxFp32Decompressor,
      limit: Int = 100000
  ): Vector[BigInt] = {
    val samples = ArrayBuffer.empty[BigInt]
    var cycles = 0
    while (!dut.io.result.valid.peek().litToBoolean && cycles < limit) {
      val ready = cycles % 7 != 3
      dut.io.out.ready.poke(ready.B)
      if (ready && dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect(samples.isEmpty.B)
        samples += dut.io.out.bits.samples(0).peek().litValue
      }
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "whole SZx inverse did not terminate")
    samples.toVector
  }

  private val allConstant = Vector(
    1, 1, 1, 0, 128,
    0, 0, 0, 0, 0, 0, 0, 1,
    0x00,
    0x3f, 0x80, 0x00, 0x00)

  private val nonconstant = Vector(
    0x01, 0x01, 0x01, 0x00, 0x80,
    0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    0x80,
    0x14, 0x40, 0x00, 0x00, 0x00,
    0x00,
    0x00, 0xf8, 0x0b, 0x00, 0x00, 0x00, 0x00, 0xf8, 0x03)

  private val diverseNonconstant = Vector(
    0x01, 0x01, 0x01, 0x00, 0x80,
    0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    0x80,
    0x1a, 0x00, 0x00, 0x00, 0x00,
    0xd0, 0x40,
    0x00, 0x33, 0x33, 0xf7, 0x00, 0x80, 0xfe, 0x02,
    0x00, 0x80, 0x01, 0x01, 0x00, 0x20, 0x0b, 0x00,
    0x20, 0x0b, 0x03, 0x16, 0x9f, 0xdc, 0x00, 0x00,
    0x00, 0x00, 0x01)

  it should "expand an exact upstream constant block" in {
    test(new SzxFp32Decompressor(128)) { dut =>
      initialize(dut)
      configure(dut, 3, allConstant.length)
      pushBytes(dut, allConstant)
      assert(collect(dut) == Vector.fill(3)(BigInt(0x3f800000L)))
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(allConstant.length.U)
      dut.io.result.bits.outputItems(0).expect(3.U)
      dut.io.result.bits.outputBytes(0).expect(12.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reconstruct an exact upstream nonconstant oracle vector" in {
    test(new SzxFp32Decompressor(128)) { dut =>
      initialize(dut)
      configure(dut, 3, nonconstant.length)
      pushBytes(dut, nonconstant)
      assert(collect(dut) == Vector(
        BigInt(0x3f800000L),
        BigInt(0x40000000L),
        BigInt(0x40400000L)))
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputItems(0).expect(3.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reconstruct the upstream diverse-sign oracle vector" in {
    test(new SzxFp32Decompressor(128)) { dut =>
      initialize(dut)
      configure(dut, 8, diverseNonconstant.length)
      pushBytes(dut, diverseNonconstant)
      assert(collect(dut) == Vector(
        BigInt(0x00000000L), BigInt(0x3dccccc0L),
        BigInt(0xbfa00000L), BigInt(0x40600000L),
        BigInt(0x42c80000L), BigInt(0xc2c80000L),
        BigInt(0x3727c580L), BigInt(0x40000000L)))
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputItems(0).expect(8.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "expose no samples for a structurally malformed upstream frame" in {
    test(new SzxFp32Decompressor(256)) { dut =>
      initialize(dut)
      val malformed = nonconstant.updated(13, 0x81)
      configure(dut, 3, malformed.length)
      pushBytes(dut, malformed)
      val observed = collect(dut)
      assert(observed.isEmpty)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
      dut.clock.step(5)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, 3, allConstant.length)
      pushBytes(dut, allConstant)
      assert(collect(dut) == Vector.fill(3)(BigInt(0x3f800000L)))
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject truncation, hold results, reuse, and recover from reset mid-frame" in {
    test(new SzxFp32Decompressor(128)) { dut =>
      initialize(dut)
      val truncated = nonconstant.dropRight(1)
      configure(dut, 3, truncated.length)
      pushBytes(dut, truncated)
      assert(collect(dut).isEmpty)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.result.bits.outputItems(0).expect(0.U)
      val failedInputItems = dut.io.result.bits.inputItems.peek().litValue
      val failedOutputItems = dut.io.result.bits.outputItems(0).peek().litValue
      val failedBlocks = dut.io.result.bits.blockCount.peek().litValue
      dut.clock.step(4)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.result.bits.inputItems.expect(failedInputItems.U)
      dut.io.result.bits.outputItems(0).expect(failedOutputItems.U)
      dut.io.result.bits.blockCount.expect(failedBlocks.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      configure(dut, 3, allConstant.length)
      pushBytes(dut, allConstant)
      assert(collect(dut) == Vector.fill(3)(BigInt(0x3f800000L)))
      val successfulInputItems = dut.io.result.bits.inputItems.peek().litValue
      val successfulOutputItems = dut.io.result.bits.outputItems(0).peek().litValue
      val successfulOutputBytes = dut.io.result.bits.outputBytes(0).peek().litValue
      val successfulBlocks = dut.io.result.bits.blockCount.peek().litValue
      dut.clock.step(4)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(successfulInputItems.U)
      dut.io.result.bits.outputItems(0).expect(successfulOutputItems.U)
      dut.io.result.bits.outputBytes(0).expect(successfulOutputBytes.U)
      dut.io.result.bits.blockCount.expect(successfulBlocks.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)

      configure(dut, 3, allConstant.length)
      dut.io.in.bits.data.poke(allConstant.head.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      var cycles = 0
      while (!dut.io.in.ready.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100, "partial inverse byte timed out before reset")
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      initialize(dut)

      configure(dut, 3, allConstant.length)
      pushBytes(dut, allConstant)
      assert(collect(dut) == Vector.fill(3)(BigInt(0x3f800000L)))
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
