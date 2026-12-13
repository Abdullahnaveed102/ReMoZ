/*
 * ReMoZ | bdp | BlockDeltaPackBlockFormatSpec
 *
 * - Serialize packed delta codes exactly under stalls.
 * - Parse the exact record and preserve packed metadata.
 */

package modularhwcomp.formats.blockdeltapack

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.BlockDeltaPackGolden
import modularhwcomp.testutil.ProtocolTestUtils.pokeByteBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Exercises the exact BDP1 block bytes and noncanonical padding checks. */
class BlockDeltaPackBlockFormatSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockDeltaPack block format"

  it should "serialize packed delta codes exactly under stalls" in {
    test(new BlockDeltaPackBlockSerializer(
      sampleBits = 16, maxBlockSize = 8)) { dut =>
      val values = Seq[BigInt](100, 104, 97, 97)
      val expected = BlockDeltaPackGolden.block(values, 16)
      val observed = ArrayBuffer.empty[(Int, Boolean)]

      dut.io.in.bits.tag.frameId.poke(31.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(4.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke(100.U)
      dut.io.in.bits.bitWidth.poke(4.U)
      dut.io.in.bits.payload.poke(BigInt("0d80", 16).U)
      dut.io.in.bits.nBits.poke(16.U)
      dut.io.in.bits.nBytes.poke(2.U)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)

      var accepted = false
      var cycles = 0
      while (observed.size < expected.size && cycles < 1000) {
        dut.io.out.ready.poke((cycles % 3 != 1).B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        if (inFire) {
          accepted = true
          dut.io.in.valid.poke(false.B)
        }
        cycles += 1
      }
      assert(accepted && observed.map(_._1).toSeq == expected)
      assert(observed.last._2 && observed.dropRight(1).forall(!_._2))
    }
  }

  it should "parse the exact record and preserve packed metadata" in {
    test(new BlockDeltaPackBlockParser(
      sampleBits = 16, maxBlockSize = 8)) { dut =>
      val bytes = BlockDeltaPackGolden.block(
        Seq[BigInt](100, 104, 97, 97), 16)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.bits.frameId.poke(32.U)
      dut.io.cfg.bits.blockSize.poke(8.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      bytes.zipWithIndex.foreach { case (value, index) =>
        pokeByteBeat(dut.io.in.bits, value, 1,
          start = false, end = index == bytes.size - 1)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.tag.frameId.expect(32.U)
      dut.io.out.bits.tag.itemCount.expect(4.U)
      dut.io.out.bits.tag.lastBlock.expect(true.B)
      dut.io.out.bits.base.expect(100.U)
      dut.io.out.bits.bitWidth.expect(4.U)
      dut.io.out.bits.payload.expect(BigInt("0d80", 16).U)
      dut.io.out.bits.nBits.expect(16.U)
      dut.io.out.bits.nBytes.expect(2.U)
    }
  }

  it should "reject nonzero fixed-width padding" in {
    test(new BlockDeltaPackBlockParser(
      sampleBits = 16, maxBlockSize = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(33.U)
      dut.io.cfg.bits.blockSize.poke(8.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      // count=3, width=3 gives nine payload bits; bit 15 is padding.
      val malformed = Seq(3, 3, 0x34, 0x12, 0x00, 0x80)
      malformed.zipWithIndex.foreach { case (value, index) =>
        pokeByteBeat(dut.io.in.bits, value, 1,
          start = false, end = index == malformed.size - 1)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }
}
