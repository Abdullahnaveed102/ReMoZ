/*
 * ReMoZ | peh | PredictiveEscapeHeaderSpec
 *
 * - Serialize the frozen Huffman header exactly under stalls.
 * - Parse valid raw, fixed, and Huffman section arithmetic.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{PredictiveEscapeHeader, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Golden bytes, all three modes, stalls, malformed inputs, and recovery. */
class PredictiveEscapeHeaderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the PEH1 40-byte header boundary"

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  private def golden(
      mode: Int,
      sideCount: Int,
      leafCount: Int,
      treeBytes: Int,
      entropyBits: Int,
      payloadBytes: Int
  ): Seq[Int] =
    Seq('P', 'E', 'H', '1').map(_.toInt) ++
      Seq(mode, 2, 1, 0) ++ le(0x1234, 2) ++ Seq(0, 0) ++
      le(8, 4) ++ le(3, 4) ++ le(4, 4) ++ le(sideCount, 4) ++
      le(leafCount, 2) ++ le(treeBytes, 2) ++
      le(entropyBits, 4) ++ le(payloadBytes, 4)

  private val rawHeader = golden(
    mode = 0,
    sideCount = 0,
    leafCount = 0,
    treeBytes = 0,
    entropyBits = 0,
    payloadBytes = 16
  )
  private val fixedHeader = golden(
    mode = 1,
    sideCount = 2,
    leafCount = 0,
    treeBytes = 0,
    entropyBits = 0,
    payloadBytes = 11
  )
  private val huffmanHeader = golden(
    mode = 2,
    sideCount = 2,
    leafCount = 3,
    treeBytes = 8,
    entropyBits = 12,
    payloadBytes = 14
  )

  private def poke(
      header: PredictiveEscapeHeader,
      mode: Int,
      sideCount: Int,
      leafCount: Int,
      treeBytes: Int,
      entropyBits: Int,
      payloadBytes: Int
  ): Unit = {
    header.mode.poke(mode.U)
    header.signedData.poke(false.B)
    header.sampleBytes.poke(2.U)
    header.frameId.poke(0x1234.U)
    header.sampleCount.poke(8.U)
    header.errorBound.poke(3.U)
    header.restartInterval.poke(4.U)
    header.sideCount.poke(sideCount.U)
    header.leafCount.poke(leafCount.U)
    header.treeBytes.poke(treeBytes.U)
    header.entropyBitCount.poke(entropyBits.U)
    header.payloadByteCount.poke(payloadBytes.U)
  }

  private def send(
      dut: PredictiveEscapeHeaderParser,
      bytes: Seq[Int]
  ): Unit = {
    bytes.zipWithIndex.foreach { case (value, index) =>
      dut.io.in.bits.data.poke(value.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
    }
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(dut: PredictiveEscapeHeaderParser): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean &&
        !dut.io.error.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20, "PEH1 header parser did not publish a result")
  }

  it should "serialize the frozen Huffman header exactly under stalls" in {
    test(new PredictiveEscapeHeaderSerializer(
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    )) { dut =>
      val random = new Random(0x50454831)
      val observed = ArrayBuffer.empty[Int]
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      poke(dut.io.in.bits, 2, 2, 3, 8, 12, 14)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (observed.size < huffmanHeader.size && cycles < 1000) {
        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == huffmanHeader.size - 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.toSeq == huffmanHeader)
    }
  }

  it should "parse valid raw, fixed, and Huffman section arithmetic" in {
    test(new PredictiveEscapeHeaderParser(
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      Seq(
        (rawHeader, 0, 0, 16),
        (fixedHeader, 1, 2, 11),
        (huffmanHeader, 2, 2, 14)
      ).foreach { case (bytes, mode, sides, payload) =>
        send(dut, bytes)
        waitForResult(dut)
        dut.io.error.valid.expect(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.mode.expect(mode.U)
        dut.io.out.bits.frameId.expect(0x1234.U)
        dut.io.out.bits.sampleCount.expect(8.U)
        dut.io.out.bits.errorBound.expect(3.U)
        dut.io.out.bits.restartInterval.expect(4.U)
        dut.io.out.bits.sideCount.expect(sides.U)
        dut.io.out.bits.payloadByteCount.expect(payload.U)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }

  it should "reject each mode when its exact payload length is inconsistent" in {
    test(new PredictiveEscapeHeaderParser(
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      Seq(rawHeader, fixedHeader, huffmanHeader).foreach { bytes =>
        val malformed = bytes.updated(36, (bytes(36) + 1) & 0xff)
        send(dut, malformed)
        waitForResult(dut)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "reject static fields and recover on the next independent header" in {
    test(new PredictiveEscapeHeaderParser(
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      send(dut, fixedHeader.updated(10, 1))
      waitForResult(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      send(dut, fixedHeader)
      waitForResult(dut)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.mode.expect(1.U)
    }
  }

  it should "reject malformed framing before publishing metadata" in {
    test(new PredictiveEscapeHeaderParser(
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    )) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.data.poke('P'.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject an invalid serializer command without leaking bytes" in {
    test(new PredictiveEscapeHeaderSerializer(
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    )) { dut =>
      dut.io.out.ready.poke(true.B)
      poke(dut.io.in.bits, 2, 2, 3, 8, 12, 15)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.out.valid.expect(false.B)
    }
  }
}
