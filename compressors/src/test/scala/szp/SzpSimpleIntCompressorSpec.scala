/*
 * ReMoZ | szp | SzpSimpleIntCompressorSpec
 *
 * - Match independent exact-rational golden bytes for 16- and 32-bit frames.
 * - Emit a header-only one-value frame.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import modularhwcomp.testutil.SzpSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Golden-byte, stall, single-value, and invalid-configuration compressor tests. */
class SzpSimpleIntCompressorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpSimpleIntCompressor"

  private def pokeConfig(
      dut: SzpSimpleIntCompressor,
      count: Int,
      bits: Int,
      blockSize: Int,
      numer: Int,
      denom: Int
  ): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frame.frameId.poke(33.U)
    dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.inputItemCount.poke(count.U)
    dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.sourceItemCount.poke(count.U)
    dut.io.cfg.bits.frame.elementBits.poke(bits.U)
    dut.io.cfg.bits.frame.signedData.poke(false.B)
    dut.io.cfg.bits.frame.flags.poke(0.U)
    dut.io.cfg.bits.blockSize.poke(blockSize.U)
    dut.io.cfg.bits.errNumer.poke(numer.U)
    dut.io.cfg.bits.errDenom.poke(denom.U)
  }

  private def compress(
      dut: SzpSimpleIntCompressor,
      values: Seq[BigInt],
      bits: Int,
      blockSize: Int,
      numer: Int,
      denom: Int
  ): (Seq[Int], BigInt, BigInt) = {
    pokeConfig(dut, values.size, bits, blockSize, numer, denom)
    dut.io.cfg.valid.poke(true.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val random = new Random(0x535a5043L + bits + values.size)
    val bytes = ArrayBuffer.empty[Int]
    var sent = 0
    var cycles = 0
    var resultStatus = BigInt(-1)
    var resultBlocks = BigInt(-1)
    while (resultStatus < 0 && cycles < 10000) {
      if (sent < values.size) {
        dut.io.in.bits.samples(0).poke(values(sent).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == values.size - 1).B)
        dut.io.in.valid.poke(true.B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(random.nextBoolean().B)
      dut.io.result.ready.poke(true.B)

      val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean) {
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        val data = dut.io.out.bits.data.peek().litValue
        (0 until count).foreach(i => bytes += ((data >> (8 * i)) & 0xff).toInt)
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        resultStatus = dut.io.result.bits.status.peek().litValue
        resultBlocks = dut.io.result.bits.blockCount.peek().litValue
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(cycles < 10000)
    assert(sent == values.size)
    (bytes.toSeq, resultStatus, resultBlocks)
  }

  it should "match independent exact-rational golden bytes for 16- and 32-bit frames" in {
    Seq(16 -> Seq[BigInt](10, 10, 11, 300, 290, 290, 65535),
      32 -> Seq[BigInt](1000000, 999999, 123456, 123456, 700000000)).foreach {
      case (bits, values) =>
        test(new SzpSimpleIntCompressor(
          bits,
          maxBlockSize = 8,
          outBytes = 4,
          useSequentialMagnitudePacker = true,
          useIterativeRationalQuantizer = true,
          useSequentialBitWidthDetector = true
        )) { dut =>
          val cfg = SzpSimpleIntGolden.Config(bits, blockSize = 3, 3, 2)
          val (observed, status, blocks) = compress(dut, values, bits, 3, 3, 2)
          assert(observed == SzpSimpleIntGolden.compress(values, cfg))
          assert(status == StreamStatus.Success.litValue)
          assert(blocks == (values.size - 1 + 2) / 3)
        }
    }
  }

  it should "emit a header-only one-value frame" in {
    test(new SzpSimpleIntCompressor(16, maxBlockSize = 8, outBytes = 4)) { dut =>
      val values = Seq[BigInt](77)
      val cfg = SzpSimpleIntGolden.Config(16, 4, 5, 2)
      val (observed, status, blocks) = compress(dut, values, 16, 4, 5, 2)
      assert(observed == SzpSimpleIntGolden.compress(values, cfg))
      assert(status == StreamStatus.Success.litValue)
      assert(blocks == 0)
    }
  }

  it should "match a fixed byte stream produced by the local C reference" in {
    test(new SzpSimpleIntCompressor(16, maxBlockSize = 8, outBytes = 4)) { dut =>
      // Seven little-endian u16 values formed by the first 14 bytes of utility.h.
      val values = Seq[BigInt](26915, 28262, 25956, 8294, 21589, 19529, 21577)
      val expected = Seq(
        0x10, 0x03, 0x03, 0x00, 0x00, 0x00, 0x02, 0x00,
        0x00, 0x00, 0x17, 0x46, 0x00, 0x00, 0x0e, 0x60,
        0x0e, 0x18, 0xb7, 0x08, 0x1f, 0xc0, 0x0e, 0x40,
        0x8a, 0x15, 0x15, 0x7d, 0xd5, 0x40
      )
      val (observed, status, blocks) = compress(dut, values, 16, 3, 3, 2)
      assert(observed == expected)
      assert(status == StreamStatus.Success.litValue)
      assert(blocks == 2)
    }
  }
}
