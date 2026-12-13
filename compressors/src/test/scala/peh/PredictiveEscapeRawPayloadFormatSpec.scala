/*
 * ReMoZ | peh | PredictiveEscapeRawPayloadFormatSpec
 *
 * - Serialize exact little-endian samples under output stalls.
 * - Reject malformed headers without leaking bytes and recover.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util.DecoupledIO
import chiseltest._
import modularhwcomp.protocol.{PredictiveEscapeHeader, PredictiveEscapeMode, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact raw bytes, retained-record identity, stalls, errors, and recovery. */
class PredictiveEscapeRawPayloadFormatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the PEH1 raw payload boundary"

  private val samples = Seq(0x1234, 0xabcd, 0x0001)
  private val golden = Seq(0x34, 0x12, 0xcd, 0xab, 0x01, 0x00)
  private val metadata = (BigInt(3) << 32) | 2

  private def pokeHeader(header: PredictiveEscapeHeader): Unit = {
    header.mode.poke(PredictiveEscapeMode.raw)
    header.signedData.poke(false.B)
    header.sampleBytes.poke(2.U)
    header.frameId.poke(0x31.U)
    header.sampleCount.poke(samples.size.U)
    header.errorBound.poke(2.U)
    header.restartInterval.poke(3.U)
    header.sideCount.poke(0.U)
    header.leafCount.poke(0.U)
    header.treeBytes.poke(0.U)
    header.entropyBitCount.poke(0.U)
    header.payloadByteCount.poke(golden.size.U)
  }

  private def sendHeader(
      valid: DecoupledIO[PredictiveEscapeHeader],
      clock: Clock
  ): Unit = {
    pokeHeader(valid.bits)
    valid.valid.poke(true.B)
    while (!valid.ready.peek().litToBoolean) clock.step()
    clock.step()
    valid.valid.poke(false.B)
  }

  it should "serialize exact little-endian samples under output stalls" in {
    test(new PredictiveEscapeRawPayloadSerializer(
      sampleBits = 16, maxFrameSamples = 8)) { dut =>
      val random = new Random(0x52415731)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      sendHeader(dut.io.cfg, dut.clock)

      dut.io.in.bits.frameId.poke(0x31.U)
      dut.io.in.bits.denseCount.poke(samples.size.U)
      dut.io.in.bits.sideCount.poke(0.U)
      dut.io.in.bits.metadata.poke(metadata.U)
      for (index <- 0 until 8) {
        dut.io.in.bits.denseData(index).poke(
          (if (index < samples.size) samples(index) else 0).U)
        dut.io.in.bits.denseNeedsSide(index).poke(false.B)
      }
      dut.io.in.bits.sideData(0).poke(0.U)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < golden.size && cycles < 500) {
        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        if (ready && dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == golden.size - 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.toSeq == golden)
    }
  }

  it should "reject malformed headers without leaking bytes and recover" in {
    test(new PredictiveEscapeRawPayloadSerializer(
      sampleBits = 16, maxFrameSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      // The strict standalone boundary checks the payload-size arithmetic
      // before accepting the retained frame or exposing a payload byte.
      pokeHeader(dut.io.cfg.bits)
      dut.io.cfg.bits.payloadByteCount.poke((golden.size + 1).U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      // The same instance must return to its idle boundary and serialize the
      // next valid transaction exactly.
      sendHeader(dut.io.cfg, dut.clock)
      dut.io.in.bits.frameId.poke(0x31.U)
      dut.io.in.bits.denseCount.poke(samples.size.U)
      dut.io.in.bits.sideCount.poke(0.U)
      dut.io.in.bits.metadata.poke(metadata.U)
      for (index <- 0 until 8) {
        dut.io.in.bits.denseData(index).poke(
          (if (index < samples.size) samples(index) else 0).U)
        dut.io.in.bits.denseNeedsSide(index).poke(false.B)
      }
      dut.io.in.bits.sideData(0).poke(0.U)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < golden.size && cycles < 100) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == golden.size - 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      assert(observed.toSeq == golden)
    }
  }

  it should "parse the exact bytes into the canonical dense-only record" in {
    test(new PredictiveEscapeRawPayloadParser(
      sampleBits = 16, maxFrameSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      sendHeader(dut.io.cfg, dut.clock)

      golden.zipWithIndex.foreach { case (byte, index) =>
        dut.io.in.bits.data.poke(byte.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == golden.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      for (_ <- 0 until 3) {
        dut.io.out.bits.frameId.expect(0x31.U)
        dut.io.out.bits.denseCount.expect(samples.size.U)
        dut.io.out.bits.sideCount.expect(0.U)
        dut.io.out.bits.metadata.expect(metadata.U)
        for (index <- 0 until 8) {
          dut.io.out.bits.denseData(index).expect(
            (if (index < samples.size) samples(index) else 0).U)
          dut.io.out.bits.denseNeedsSide(index).expect(false.B)
        }
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject malformed framing and recover for a new payload" in {
    test(new PredictiveEscapeRawPayloadParser(
      sampleBits = 16, maxFrameSamples = 8)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      sendHeader(dut.io.cfg, dut.clock)
      dut.io.in.bits.data.poke(golden.head.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()

      sendHeader(dut.io.cfg, dut.clock)
      golden.zipWithIndex.foreach { case (byte, index) =>
        dut.io.in.bits.data.poke(byte.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == golden.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 20) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20)
    }
  }
}
