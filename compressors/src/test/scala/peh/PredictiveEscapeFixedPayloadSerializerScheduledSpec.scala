/*
 * ReMoZ | peh | PredictiveEscapeFixedPayloadSerializerScheduledSpec
 *
 * - Emit exact bytes for short lengths and repeated zero-side frames.
 * - Withhold configuration on deep corruption and recover after errors.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{PredictiveEscapeHeader, PredictiveEscapeMode, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Locks exact fixed-payload bytes, frame-first validation, backpressure, and
  * local recovery for the scheduled physical implementation.
  */
class PredictiveEscapeFixedPayloadSerializerScheduledSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "PredictiveEscapeFixedPayloadSerializerScheduled"

  private def packedDenseBytes(codes: Seq[Int]): Seq[Int] = {
    val packed = codes.zipWithIndex.foldLeft(BigInt(0)) {
      case (bits, (code, index)) =>
        bits | (BigInt(code & 0x7f) << (7 * index))
    }
    (0 until ((codes.size * 7 + 7) / 8)).map { index =>
      ((packed >> (8 * index)) & 0xff).toInt
    }
  }

  private def goldenBytes(codes: Seq[Int], side: Seq[Int]): Seq[Int] =
    packedDenseBytes(codes) ++ side.flatMap { value =>
      Seq(value & 0xff, (value >> 8) & 0xff)
    }

  private def metadata(sampleCount: Int, errorBound: Int = 3): BigInt =
    (BigInt(sampleCount) << 32) | BigInt(errorBound)

  private def initialize(
      dut: PredictiveEscapeFixedPayloadSerializerScheduled
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def pokeHeader(
      header: PredictiveEscapeHeader,
      codes: Seq[Int],
      side: Seq[Int],
      frameId: Int,
      frameIdOverride: Option[Int] = None
  ): Unit = {
    header.mode.poke(PredictiveEscapeMode.fixed)
    header.signedData.poke(false.B)
    header.sampleBytes.poke(2.U)
    header.frameId.poke(frameIdOverride.getOrElse(frameId).U)
    header.sampleCount.poke(codes.size.U)
    header.errorBound.poke(3.U)
    header.restartInterval.poke(codes.size.U)
    header.sideCount.poke(side.size.U)
    header.leafCount.poke(0.U)
    header.treeBytes.poke(0.U)
    header.entropyBitCount.poke(0.U)
    header.payloadByteCount.poke(goldenBytes(codes, side).size.U)
  }

  private def pokeFrame(
      dut: PredictiveEscapeFixedPayloadSerializerScheduled,
      codes: Seq[Int],
      side: Seq[Int],
      frameId: Int,
      maxItems: Int,
      corruptDensePadding: Boolean = false,
      corruptSentinel: Boolean = false,
      corruptCardinality: Boolean = false
  ): Unit = {
    dut.io.in.bits.frameId.poke(frameId.U)
    dut.io.in.bits.denseCount.poke(codes.size.U)
    dut.io.in.bits.sideCount.poke(
      (if (corruptCardinality) math.max(0, side.size - 1) else side.size).U)
    dut.io.in.bits.metadata.poke(metadata(codes.size).U)
    for (index <- 0 until maxItems) {
      val used = index < codes.size
      val code =
        if (used) codes(index)
        else if (corruptDensePadding && index == maxItems - 1) 1
        else 0
      dut.io.in.bits.denseData(index).poke(code.U)
      val canonicalNeedsSide = used && codes(index) == 0
      dut.io.in.bits.denseNeedsSide(index).poke(
        (if (corruptSentinel && index == 0) !canonicalNeedsSide
         else canonicalNeedsSide).B)
      dut.io.in.bits.sideData(index).poke(
        (if (index < side.size) side(index) else 0).U)
    }
  }

  private def captureFrame(
      dut: PredictiveEscapeFixedPayloadSerializerScheduled,
      codes: Seq[Int],
      side: Seq[Int],
      frameId: Int,
      maxItems: Int,
      maxCycles: Int = 500
  ): Unit = {
    pokeFrame(dut, codes, side, frameId, maxItems)
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < maxCycles) {
      dut.io.cfg.ready.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < maxCycles)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 10) {
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 10)
  }

  private def runValidFrame(
      dut: PredictiveEscapeFixedPayloadSerializerScheduled,
      codes: Seq[Int],
      side: Seq[Int],
      frameId: Int,
      maxItems: Int,
      random: Random
  ): Unit = {
    val golden = goldenBytes(codes, side)
    captureFrame(dut, codes, side, frameId, maxItems)

    pokeHeader(dut.io.cfg.bits, codes, side, frameId)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.io.error.valid.expect(false.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val observed = ArrayBuffer.empty[Int]
    var cycles = 0
    while (observed.size < golden.size && cycles < 2000) {
      val ready = random.nextBoolean()
      dut.io.out.ready.poke(ready.B)
      dut.io.error.valid.expect(false.B)
      if (ready && dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
        dut.io.out.bits.frameEnd.expect(
          (observed.size == golden.size - 1).B)
        observed += dut.io.out.bits.data.peek().litValue.toInt
      }
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 2000)
    assert(
      observed.toSeq == golden,
      "observed=" + observed.mkString(",") +
        " golden=" + golden.mkString(",")
    )
    dut.io.out.ready.poke(false.B)
  }

  it should "emit exact bytes for short lengths and repeated zero-side frames" in {
    test(new PredictiveEscapeFixedPayloadSerializerScheduled(
      sampleBits = 16,
      maxFrameSamples = 8
    )) { dut =>
      initialize(dut)
      val random = new Random(0x53434845)

      for (count <- 1 to 8) {
        val codes = (0 until count).map { index =>
          if (index % 3 == 1) 0
          else math.max(1, (index * 29 + count * 7) & 0x7f)
        }
        val side = codes.indices.collect {
          case index if codes(index) == 0 =>
            (0x1234 + index * 0x1111 + count) & 0xffff
        }
        runValidFrame(dut, codes, side, 0x40 + count, 8, random)
      }

      // Consecutive all-escape records include both zero and maximum side data.
      val allEscapeCodes = Seq.fill(8)(0)
      val allEscapeSide = Seq(0, 0xffff, 1, 0x8000, 7, 0x1234, 9, 0xabcd)
      runValidFrame(dut, allEscapeCodes, allEscapeSide, 0x61, 8, random)
      runValidFrame(dut, Seq(1, 2, 3, 4), Seq.empty, 0x62, 8, random)
    }
  }

  it should "withhold configuration on deep corruption and recover after errors" in {
    test(new PredictiveEscapeFixedPayloadSerializerScheduled(
      sampleBits = 16,
      maxFrameSamples = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val codes = Seq(5, 0, 7, 9)
      val side = Seq(0x3456)
      val frameId = 0x72

      pokeHeader(dut.io.cfg.bits, codes, side, frameId)
      dut.io.cfg.valid.poke(true.B)
      pokeFrame(
        dut,
        codes,
        side,
        frameId,
        maxItems = 8,
        corruptDensePadding = true
      )
      dut.io.in.valid.poke(true.B)

      var inputAccepted = false
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 100) {
        dut.io.cfg.ready.expect(false.B)
        dut.io.out.valid.expect(false.B)
        if (dut.io.in.ready.peek().litToBoolean) inputAccepted = true
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
          sawError = true
        }
        dut.clock.step()
        if (inputAccepted) dut.io.in.valid.poke(false.B)
        cycles += 1
      }
      assert(inputAccepted && sawError)
      dut.io.cfg.valid.poke(false.B)
      dut.clock.step()

      // A fully validated frame followed by a mismatched header is also
      // rejected before any byte is exposed.
      captureFrame(dut, codes, side, frameId, 8)
      pokeHeader(
        dut.io.cfg.bits,
        codes,
        side,
        frameId,
        frameIdOverride = Some(frameId + 1)
      )
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.clock.step()

      // Header arithmetic remains strict by default. This differs from the
      // identity mismatch above: the frame matches, but the advertised byte
      // count is not the exact fixed-payload size.
      captureFrame(dut, codes, side, frameId + 1, 8)
      pokeHeader(dut.io.cfg.bits, codes, side, frameId + 1)
      dut.io.cfg.bits.payloadByteCount.poke(
        (goldenBytes(codes, side).size + 1).U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.clock.step()

      runValidFrame(
        dut,
        codes,
        side,
        frameId + 2,
        8,
        new Random(0x7265636f)
      )
    }
  }

  it should "cover the full explicit-memory frame depth" in {
    test(new PredictiveEscapeFixedPayloadSerializerScheduled(
      sampleBits = 16,
      maxFrameSamples = 64,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val codes = (0 until 64).map { index =>
        if (index % 5 == 0) 0 else ((index * 37) & 0x7f) max 1
      }
      val side = codes.indices.collect {
        case index if codes(index) == 0 => (index * 1009) & 0xffff
      }
      runValidFrame(
        dut,
        codes,
        side,
        frameId = 0x93,
        maxItems = 64,
        random = new Random(0x66756c6c)
      )
    }
  }
}
