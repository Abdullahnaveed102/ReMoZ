/*
 * ReMoZ | boh | BlockOffsetHuffmanHeaderSpec
 *
 * - Serialize the frozen 28-byte contract under stalls.
 * - Parse every field and reject inconsistent section arithmetic.
 */

package modularhwcomp.formats.blockoffsethuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact-byte, arithmetic, backpressure, malformed, and recovery checks. */
class BlockOffsetHuffmanHeaderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the BOH1 header boundary"

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  private val compressedHeader =
    Seq('B', 'O', 'H', '1').map(_.toInt) ++
      Seq(0x02, 0x02, 0x04, 0x00) ++
      le(8, 4) ++ le(2, 2) ++ le(3, 2) ++ le(11, 2) ++
      Seq(0, 0) ++ le(12, 4) ++ le(17, 4)

  private def pokeCompressed(header: BlockOffsetHuffmanHeader): Unit = {
    header.raw.poke(false.B)
    header.signedData.poke(true.B)
    header.sampleBytes.poke(2.U)
    header.blockSize.poke(4.U)
    header.sampleCount.poke(8.U)
    header.blockCount.poke(2.U)
    header.leafCount.poke(3.U)
    header.treeBytes.poke(11.U)
    header.entropyBitCount.poke(12.U)
    header.payloadByteCount.poke(17.U)
  }

  private def send(
      dut: BlockOffsetHuffmanHeaderParser,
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

  private def waitForParserResult(
      dut: BlockOffsetHuffmanHeaderParser
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean &&
        !dut.io.error.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20,
      "BOH1 header parser did not publish data or an error")
  }

  it should "serialize the frozen 28-byte contract under stalls" in {
    test(new BlockOffsetHuffmanHeaderSerializer()) { dut =>
      val random = new Random(0xb0a1)
      val observed = ArrayBuffer.empty[Int]
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      pokeCompressed(dut.io.in.bits)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (observed.size < compressedHeader.size && cycles < 1000) {
        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == compressedHeader.size - 1).B
          )
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.toSeq == compressedHeader)
    }
  }

  it should "parse every field and reject inconsistent section arithmetic" in {
    test(new BlockOffsetHuffmanHeaderParser(sampleBits = 16)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      send(dut, compressedHeader)
      waitForParserResult(dut)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.raw.expect(false.B)
      dut.io.out.bits.signedData.expect(true.B)
      dut.io.out.bits.sampleBytes.expect(2.U)
      dut.io.out.bits.blockSize.expect(4.U)
      dut.io.out.bits.sampleCount.expect(8.U)
      dut.io.out.bits.blockCount.expect(2.U)
      dut.io.out.bits.leafCount.expect(3.U)
      dut.io.out.bits.treeBytes.expect(11.U)
      dut.io.out.bits.entropyBitCount.expect(12.U)
      dut.io.out.bits.payloadByteCount.expect(17.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.out.ready.poke(false.B)
      send(dut, compressedHeader.updated(24, 18))
      waitForParserResult(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "validate raw mode and recover after a reserved-byte error" in {
    test(new BlockOffsetHuffmanHeaderParser(sampleBits = 16)) { dut =>
      val raw =
        Seq('B', 'O', 'H', '1').map(_.toInt) ++
          Seq(0x03, 0x02, 0x04, 0x00) ++
          le(3, 4) ++ Seq.fill(8)(0) ++ le(0, 4) ++ le(6, 4)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      send(dut, raw.updated(18, 1))
      waitForParserResult(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      send(dut, raw)
      waitForParserResult(dut)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.raw.expect(true.B)
      dut.io.out.bits.payloadByteCount.expect(6.U)
    }
  }

  it should "reject an invalid serializer command without emitting bytes" in {
    test(new BlockOffsetHuffmanHeaderSerializer()) { dut =>
      dut.io.out.ready.poke(true.B)
      pokeCompressed(dut.io.in.bits)
      dut.io.in.bits.treeBytes.poke(10.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.out.valid.expect(false.B)
    }
  }
}

