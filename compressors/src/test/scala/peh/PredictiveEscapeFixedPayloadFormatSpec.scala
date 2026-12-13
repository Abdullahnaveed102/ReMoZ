/*
 * ReMoZ | peh | PredictiveEscapeFixedPayloadFormatSpec
 *
 * - Serialize LSB-first codes followed by little-endian side values.
 * - Parse exact codes and reconstruct the implicit side bitmap.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util.DecoupledIO
import chiseltest._
import modularhwcomp.protocol.{PredictiveEscapeHeader, PredictiveEscapeMode, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact fixed bytes, code-zero side semantics, padding, stalls, and recovery. */
class PredictiveEscapeFixedPayloadFormatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the PEH1 fixed payload boundary"

  private val codes = Seq(0, 1, 127, 2, 0)
  private val side = Seq(0x1234, 0xabcd)
  private val densePayload = codes.zipWithIndex.foldLeft(BigInt(0)) {
    case (payload, (code, index)) => payload | (BigInt(code) << (7 * index))
  }
  private val denseBytes = (0 until 5).map { index =>
    ((densePayload >> (8 * index)) & 0xff).toInt
  }
  private val golden = denseBytes ++ Seq(0x34, 0x12, 0xcd, 0xab)
  private val bitmap = (BigInt(1) << 0) | (BigInt(1) << 4)
  private val metadata = (BigInt(5) << 32) | 3

  private def pokeHeader(header: PredictiveEscapeHeader): Unit = {
    header.mode.poke(PredictiveEscapeMode.fixed)
    header.signedData.poke(false.B)
    header.sampleBytes.poke(2.U)
    header.frameId.poke(0x32.U)
    header.sampleCount.poke(codes.size.U)
    header.errorBound.poke(3.U)
    header.restartInterval.poke(5.U)
    header.sideCount.poke(side.size.U)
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

  private def sendBytes(
      dut: PredictiveEscapeFixedPayloadParser,
      bytes: Seq[Int]
  ): Unit = {
    bytes.zipWithIndex.foreach { case (byte, index) =>
      dut.io.in.bits.data.poke(byte.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
    }
    dut.io.in.valid.poke(false.B)
  }

  it should "serialize LSB-first codes followed by little-endian side values" in {
    test(new PredictiveEscapeFixedPayloadSerializer(
      sampleBits = 16, maxFrameSamples = 8)) { dut =>
      val random = new Random(0x46495831)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      sendHeader(dut.io.cfg, dut.clock)

      dut.io.in.bits.frameId.poke(0x32.U)
      dut.io.in.bits.denseCount.poke(codes.size.U)
      dut.io.in.bits.sideCount.poke(side.size.U)
      dut.io.in.bits.metadata.poke(metadata.U)
      dut.io.in.bits.densePayload.poke(densePayload.U)
      dut.io.in.bits.denseNeedsSide.poke(bitmap.U)
      for (index <- 0 until 8) {
        dut.io.in.bits.sideData(index).poke(
          (if (index < side.size) side(index) else 0).U)
      }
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

  it should "parse exact codes and reconstruct the implicit side bitmap" in {
    test(new PredictiveEscapeFixedPayloadParser(
      sampleBits = 16, maxFrameSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      sendHeader(dut.io.cfg, dut.clock)
      sendBytes(dut, golden)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      for (_ <- 0 until 3) {
        dut.io.out.bits.frameId.expect(0x32.U)
        dut.io.out.bits.denseCount.expect(codes.size.U)
        dut.io.out.bits.sideCount.expect(side.size.U)
        dut.io.out.bits.metadata.expect(metadata.U)
        dut.io.out.bits.densePayload.expect(densePayload.U)
        dut.io.out.bits.denseNeedsSide.expect(bitmap.U)
        dut.io.out.bits.sideData(0).expect(side(0).U)
        dut.io.out.bits.sideData(1).expect(side(1).U)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject nonzero final padding and recover for canonical bytes" in {
    test(new PredictiveEscapeFixedPayloadParser(
      sampleBits = 16, maxFrameSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      sendHeader(dut.io.cfg, dut.clock)
      sendBytes(dut, golden.updated(4, golden(4) | 0x80))
      var cycles = 0
      while (!dut.io.error.valid.peek().litToBoolean && cycles < 20) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()

      sendHeader(dut.io.cfg, dut.clock)
      sendBytes(dut, golden)
      cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 20) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20)
    }
  }

  it should "reject a serializer bitmap that disagrees with code zero" in {
    test(new PredictiveEscapeFixedPayloadSerializer(
      sampleBits = 16, maxFrameSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      sendHeader(dut.io.cfg, dut.clock)
      dut.io.in.bits.frameId.poke(0x32.U)
      dut.io.in.bits.denseCount.poke(codes.size.U)
      dut.io.in.bits.sideCount.poke(side.size.U)
      dut.io.in.bits.metadata.poke(metadata.U)
      dut.io.in.bits.densePayload.poke(densePayload.U)
      dut.io.in.bits.denseNeedsSide.poke(0.U)
      for (index <- 0 until 8) {
        dut.io.in.bits.sideData(index).poke(
          (if (index < side.size) side(index) else 0).U)
      }
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
    }
  }
}
