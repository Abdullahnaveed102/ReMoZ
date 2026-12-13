/*
 * ReMoZ | szx | SzxFp32BlockedStreamParserSpec
 *
 * - Parse an exact all-constant upstream frame.
 * - Recover block-order artifacts from the sectioned upstream stream.
 */

package modularhwcomp.formats.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Exact inverse-layout and fail-closed tests for the upstream SZx parser. */
class SzxFp32BlockedStreamParserSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32BlockedStreamParser"

  private case class BlockRecord(
      index: Int,
      count: Int,
      last: Boolean,
      constant: Boolean,
      requiredBits: Int,
      median: BigInt)
  private case class ResidualRecord(
      block: Int,
      count: Int,
      position: Int,
      requiredBytes: Int,
      leading: Int,
      transmitted: Int,
      bytes: BigInt)

  private def initialize(dut: SzxFp32BlockedStreamParser): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.block.ready.poke(false.B)
    dut.io.residual.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def configure(
      dut: SzxFp32BlockedStreamParser,
      samples: Int,
      inputBytes: Option[Int] = None
  ): Unit = {
    dut.io.cfg.bits.contractVersion.poke(1.U)
    dut.io.cfg.bits.frameId.poke(37.U)
    dut.io.cfg.bits.inputCountKnown.poke(inputBytes.nonEmpty.B)
    dut.io.cfg.bits.inputItemCount.poke(inputBytes.getOrElse(0).U)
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
      dut: SzxFp32BlockedStreamParser,
      bytes: Vector[Int]
  ): Unit = {
    bytes.indices.foreach { index =>
      dut.io.in.bits.data.poke(bytes(index).U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index + 1 == bytes.length).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
  }

  private def collect(
      dut: SzxFp32BlockedStreamParser,
      limit: Int = 50000
  ): (Vector[BlockRecord], Vector[ResidualRecord]) = {
    val blocks = ArrayBuffer.empty[BlockRecord]
    val residuals = ArrayBuffer.empty[ResidualRecord]
    var cycles = 0
    while (!dut.io.result.valid.peek().litToBoolean && cycles < limit) {
      val blockReady = cycles % 5 != 1
      val residualReady = cycles % 7 != 2
      dut.io.block.ready.poke(blockReady.B)
      dut.io.residual.ready.poke(residualReady.B)
      if (blockReady && dut.io.block.valid.peek().litToBoolean) {
        dut.io.block.bits.tag.frameId.expect(37.U)
        dut.io.block.bits.isValid.expect(true.B)
        dut.io.block.bits.status.expect(StreamStatus.Success)
        blocks += BlockRecord(
          dut.io.block.bits.tag.blockIndex.peek().litValue.toInt,
          dut.io.block.bits.tag.itemCount.peek().litValue.toInt,
          dut.io.block.bits.tag.lastBlock.peek().litToBoolean,
          dut.io.block.bits.constantBlock.peek().litToBoolean,
          dut.io.block.bits.requiredBits.peek().litValue.toInt,
          dut.io.block.bits.storedMedianBits.peek().litValue)
      }
      if (residualReady && dut.io.residual.valid.peek().litToBoolean) {
        dut.io.residual.bits.tag.frameId.expect(37.U)
        residuals += ResidualRecord(
          dut.io.residual.bits.tag.blockIndex.peek().litValue.toInt,
          dut.io.residual.bits.tag.itemCount.peek().litValue.toInt,
          dut.io.residual.bits.position.peek().litValue.toInt,
          dut.io.residual.bits.requiredBytes.peek().litValue.toInt,
          dut.io.residual.bits.leadingBytes.peek().litValue.toInt,
          dut.io.residual.bits.transmittedBytes.peek().litValue.toInt,
          dut.io.residual.bits.residualBytes.peek().litValue)
      }
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "SZx parser did not reach a terminal result")
    (blocks.toVector, residuals.toVector)
  }

  private def finish(
      dut: SzxFp32BlockedStreamParser,
      status: StreamStatus.Type,
      inputBytes: Int,
      blocks: Int,
      residuals: Int
  ): Unit = {
    dut.io.result.bits.status.expect(status)
    dut.io.result.bits.inputItems.expect(inputBytes.U)
    dut.io.result.bits.blockCount.expect(blocks.U)
    dut.io.result.bits.outputItems(0).expect(blocks.U)
    dut.io.result.bits.outputItems(1).expect(residuals.U)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
  }

  private val allConstant = Vector(
    1, 1, 1, 0, 128,
    0, 0, 0, 0, 0, 0, 0, 1,
    0x00,
    0x3f, 0x80, 0x00, 0x00)

  private val mixed = Vector(
    1, 1, 1, 0, 128,
    0, 0, 0, 0, 0, 0, 0, 1,
    0x40,
    0x3f, 0x80, 0x00, 0x00,
    16, 0x40, 0x00, 0x00, 0x00,
    0x00,
    0xd4, 0xc3)

  it should "parse an exact all-constant upstream frame" in {
    test(new SzxFp32BlockedStreamParser(4096)) { dut =>
      initialize(dut)
      configure(dut, samples = 3, inputBytes = Some(allConstant.length))
      pushBytes(dut, allConstant)
      val (blocks, residuals) = collect(dut)
      assert(blocks == Vector(BlockRecord(
        0, 3, last = true, constant = true, 0, BigInt(0x3f800000L))))
      assert(residuals.isEmpty)
      finish(dut, StreamStatus.Success, allConstant.length, 1, 0)
    }
  }

  it should "recover block-order artifacts from the sectioned upstream stream" in {
    test(new SzxFp32BlockedStreamParser(4096)) { dut =>
      initialize(dut)
      configure(dut, samples = 129)
      pushBytes(dut, mixed)
      val (blocks, residuals) = collect(dut)
      assert(blocks == Vector(
        BlockRecord(0, 128, last = false, constant = true,
          0, BigInt(0x3f800000L)),
        BlockRecord(1, 1, last = true, constant = false,
          16, BigInt(0x40000000L))))
      assert(residuals == Vector(ResidualRecord(
        1, 1, 0, 2, 0, 2, BigInt(0xc3d4))))
      finish(dut, StreamStatus.Success, mixed.length, 2, 1)
    }
  }

  it should "parse every upstream leading-byte reuse case" in {
    test(new SzxFp32BlockedStreamParser(128)) { dut =>
      initialize(dut)
      val stream = Vector(
        1, 1, 1, 0, 128,
        0, 0, 0, 0, 0, 0, 0, 0,
        0x80,
        16, 0x3f, 0x80, 0x00, 0x00,
        0x1b, 0x00,
        0x11, 0x22, 0x33, 0x44, 0x55)
      configure(dut, samples = 5)
      pushBytes(dut, stream)
      val (blocks, residuals) = collect(dut)
      assert(blocks == Vector(BlockRecord(
        0, 5, last = true, constant = false,
        16, BigInt(0x3f800000L))))
      assert(residuals == Vector(
        ResidualRecord(0, 5, 0, 2, 0, 2, BigInt(0x2211)),
        ResidualRecord(0, 5, 1, 2, 1, 1, BigInt(0x33)),
        ResidualRecord(0, 5, 2, 2, 2, 0, BigInt(0)),
        ResidualRecord(0, 5, 3, 2, 3, 0, BigInt(0)),
        ResidualRecord(0, 5, 4, 2, 0, 2, BigInt(0x5544))))
      finish(dut, StreamStatus.Success, stream.length, 1, 5)
    }
  }

  it should "reject dirty low padding before exposing an artifact" in {
    test(new SzxFp32BlockedStreamParser(4096)) { dut =>
      initialize(dut)
      val dirty = mixed.updated(13, 0x41)
      configure(dut, samples = 129)
      pushBytes(dut, dirty)
      val (blocks, residuals) = collect(dut)
      assert(blocks.isEmpty && residuals.isEmpty)
      finish(dut, StreamStatus.MalformedStream, dirty.length, 2, 0)
    }
  }

  it should "reject trailing and truncated residual bytes atomically" in {
    test(new SzxFp32BlockedStreamParser(4096)) { dut =>
      initialize(dut)
      val trailing = allConstant :+ 0x55
      configure(dut, samples = 3)
      pushBytes(dut, trailing)
      val first = collect(dut)
      assert(first._1.isEmpty && first._2.isEmpty)
      dut.clock.step(4)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.result.bits.inputItems.expect(trailing.length.U)
      finish(dut, StreamStatus.MalformedStream, trailing.length, 1, 0)

      configure(dut, samples = 129)
      val truncated = mixed.dropRight(1)
      pushBytes(dut, truncated)
      val second = collect(dut)
      assert(second._1.isEmpty && second._2.isEmpty)
      finish(dut, StreamStatus.MalformedStream, truncated.length, 2, 0)

      configure(dut, samples = 3, inputBytes = Some(allConstant.length))
      pushBytes(dut, allConstant)
      val recovered = collect(dut)
      assert(recovered._1 == Vector(BlockRecord(
        0, 3, last = true, constant = true, 0,
        BigInt(0x3f800000L))))
      assert(recovered._2.isEmpty)
      finish(dut, StreamStatus.Success, allConstant.length, 1, 0)
    }
  }

  it should "enforce a caller-supplied compressed byte count" in {
    test(new SzxFp32BlockedStreamParser(128)) { dut =>
      initialize(dut)
      configure(dut, samples = 3, inputBytes = Some(allConstant.length + 1))
      pushBytes(dut, allConstant)
      dut.clock.step()
      dut.io.block.valid.expect(false.B)
      dut.io.residual.valid.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.LengthMismatch)
    }
  }
}
