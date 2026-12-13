/*
 * ReMoZ | peh | PredictiveEscapeFixedPayloadParserScheduledSpec
 *
 * - Reconstruct a full canonical record and hold it under stalls.
 * - Reject nonzero terminal padding and recover.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{PredictiveEscapeHeader, PredictiveEscapeMode, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Direct checks for the timing-oriented fixed parser: exact reconstruction,
  * backpressure stability, incremental padding checks, and local recovery.
  */
class PredictiveEscapeFixedPayloadParserScheduledSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "PredictiveEscapeFixedPayloadParserScheduled"

  private def encode(codes: Seq[Int], side: Seq[Int]): Seq[Int] = {
    val packed = codes.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (code, index)) =>
        value | (BigInt(code & 0x7f) << (7 * index))
    }
    val denseBytes = (codes.size * 7 + 7) / 8
    (0 until denseBytes).map { index =>
      ((packed >> (8 * index)) & 0xff).toInt
    } ++ side.flatMap(value => Seq(value & 0xff, (value >> 8) & 0xff))
  }

  private def pokeHeader(
      header: PredictiveEscapeHeader,
      sampleCount: Int,
      sideCount: Int,
      payloadBytes: Int,
      frameId: Int = 0x51
  ): Unit = {
    header.mode.poke(PredictiveEscapeMode.fixed)
    header.signedData.poke(false.B)
    header.sampleBytes.poke(2.U)
    header.frameId.poke(frameId.U)
    header.sampleCount.poke(sampleCount.U)
    header.errorBound.poke(3.U)
    header.restartInterval.poke(sampleCount.U)
    header.sideCount.poke(sideCount.U)
    header.leafCount.poke(0.U)
    header.treeBytes.poke(0.U)
    header.entropyBitCount.poke(0.U)
    header.payloadByteCount.poke(payloadBytes.U)
  }

  private def sendHeader(
      dut: PredictiveEscapeFixedPayloadParserScheduled,
      sampleCount: Int,
      sideCount: Int,
      payloadBytes: Int
  ): Unit = {
    pokeHeader(
      dut.io.cfg.bits, sampleCount, sideCount, payloadBytes)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendBytes(
      dut: PredictiveEscapeFixedPayloadParserScheduled,
      bytes: Seq[Int],
      insertStalls: Boolean = false,
      completeFrameBytes: Option[Int] = None
  ): Unit = {
    val physicalFrameBytes = completeFrameBytes.getOrElse(bytes.size)
    bytes.zipWithIndex.foreach { case (byte, index) =>
      if (insertStalls && index % 3 == 1) {
        dut.io.in.valid.poke(false.B)
        dut.clock.step()
      }
      dut.io.in.bits.data.poke(byte.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke(
        (index == physicalFrameBytes - 1).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
    }
    dut.io.in.valid.poke(false.B)
  }

  private def awaitOutput(
      dut: PredictiveEscapeFixedPayloadParserScheduled,
      limit: Int = 1000
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "scheduled parser did not publish a frame")
  }

  private def awaitError(
      dut: PredictiveEscapeFixedPayloadParserScheduled,
      limit: Int = 1000
  ): Unit = {
    var cycles = 0
    while (!dut.io.error.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "scheduled parser did not report malformed input")
    dut.io.error.bits.expect(StreamStatus.MalformedStream)
    dut.io.out.valid.expect(false.B)
  }

  it should "reconstruct a full canonical record and hold it under stalls" in {
    val codes = (0 until 64).map { index =>
      if (index % 11 == 0) 0 else ((index * 9 + 1) & 0x7f)
    }
    val side = codes.indices.filter(index => codes(index) == 0)
      .map(index => 0x1200 + index)
    val bytes = encode(codes, side)

    test(new PredictiveEscapeFixedPayloadParserScheduled(
      sampleBits = 16, maxFrameSamples = 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      sendHeader(dut, codes.size, side.size, bytes.size)
      sendBytes(dut, bytes, insertStalls = true)
      awaitOutput(dut)

      for (_ <- 0 until 4) {
        dut.io.out.bits.frameId.expect(0x51.U)
        dut.io.out.bits.denseCount.expect(codes.size.U)
        dut.io.out.bits.sideCount.expect(side.size.U)
        codes.zipWithIndex.foreach { case (code, index) =>
          dut.io.out.bits.denseData(index).expect(code.U)
          dut.io.out.bits.denseNeedsSide(index).expect((code == 0).B)
        }
        side.zipWithIndex.foreach { case (value, index) =>
          dut.io.out.bits.sideData(index).expect(value.U)
        }
        dut.clock.step()
      }

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject nonzero terminal padding and recover" in {
    val codes = Seq(0, 1, 127, 2, 0)
    val side = Seq(0x1234, 0xabcd)
    val canonical = encode(codes, side)
    val denseBytes = (codes.size * 7 + 7) / 8
    val corrupted = canonical.updated(
      denseBytes - 1, canonical(denseBytes - 1) | 0x80)

    test(new PredictiveEscapeFixedPayloadParserScheduled(
      sampleBits = 16, maxFrameSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      sendHeader(dut, codes.size, side.size, corrupted.size)
      sendBytes(
        dut,
        corrupted.take(denseBytes),
        completeFrameBytes = Some(corrupted.size)
      )
      awaitError(dut)
      dut.clock.step()

      sendHeader(dut, codes.size, side.size, canonical.size)
      sendBytes(dut, canonical)
      awaitOutput(dut)
      dut.io.out.bits.denseData(2).expect(127.U)
      dut.clock.step()
    }
  }

  it should "reject an escape-count mismatch without leaking a frame" in {
    val declaredCodes = Seq(0, 1, 2, 3, 0)
    val malformedCodes = Seq(0, 0, 2, 3, 0)
    val side = Seq(0x1111, 0x2222)
    val malformed = encode(malformedCodes, side)
    val canonical = encode(declaredCodes, side)

    test(new PredictiveEscapeFixedPayloadParserScheduled(
      sampleBits = 16, maxFrameSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      sendHeader(dut, malformedCodes.size, side.size, malformed.size)
      val denseBytes = (malformedCodes.size * 7 + 7) / 8
      sendBytes(
        dut,
        malformed.take(denseBytes),
        completeFrameBytes = Some(malformed.size)
      )
      awaitError(dut)
      dut.clock.step()

      sendHeader(dut, declaredCodes.size, side.size, canonical.size)
      sendBytes(dut, canonical)
      awaitOutput(dut)
      dut.io.out.bits.sideCount.expect(2.U)
      dut.clock.step()
    }
  }
}
