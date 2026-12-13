/*
 * ReMoZ | bdp | BlockDeltaPackHeaderSpec
 *
 * - Emit the exact independent header under backpressure.
 * - Parse valid fields and reject reserved flags.
 */

package modularhwcomp.formats.blockdeltapack

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{BlockDeltaPackCodecConfig, StreamStatus}
import modularhwcomp.testutil.BlockDeltaPackGolden
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeByteBeat}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Locks the BDP1 magic, field order, byte order, markers, and validation. */
class BlockDeltaPackHeaderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockDeltaPack header"

  private def pokeConfig(
      cfg: BlockDeltaPackCodecConfig,
      count: BigInt,
      blockSize: Int,
      signed: Boolean
  ): Unit = {
    pokeCommand(cfg.frame, 21, count, count, elementBits = 16, signed = signed)
    cfg.blockSize.poke(blockSize.U)
  }

  it should "emit the exact independent header under backpressure" in {
    test(new BlockDeltaPackHeaderSerializer(maxBlockSize = 64)) { dut =>
      val count = BigInt("0102030405060708", 16)
      val expected = BlockDeltaPackGolden.header(16, 37, count, signed = true)
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val random = new Random(0xbd01)

      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      pokeConfig(dut.io.cfg.bits, count, 37, signed = true)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var cycles = 0
      while (observed.size < expected.size && cycles < 1000) {
        dut.io.out.ready.poke(random.nextBoolean().B)
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.map(_._1).toSeq == expected)
      assert(observed.head._2 && observed.tail.forall(!_._2))
      assert(observed.forall(!_._3))
    }
  }

  it should "parse valid fields and reject reserved flags" in {
    test(new BlockDeltaPackHeaderParser(
      sampleBits = 16, maxBlockSize = 64)) { dut =>
      def send(bytes: Seq[Int], endOnLast: Boolean = false): Unit = {
        bytes.zipWithIndex.foreach { case (value, index) =>
          pokeByteBeat(dut.io.in.bits, value, 1,
            start = index == 0, end = endOnLast && index == bytes.size - 1)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
      }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      val valid = BlockDeltaPackGolden.header(16, 37, 1234, signed = true)
      send(valid)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.elementBits.expect(16.U)
      dut.io.out.bits.blockSize.expect(37.U)
      dut.io.out.bits.signedData.expect(true.B)
      dut.io.out.bits.sourceItemCount.expect(1234.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.out.ready.poke(false.B)
      val malformed = valid.updated(6, 0x80)
      send(malformed)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "end an empty frame on the final header byte" in {
    test(new BlockDeltaPackHeaderSerializer(maxBlockSize = 8)) { dut =>
      dut.io.out.ready.poke(true.B)
      pokeConfig(dut.io.cfg.bits, 0, 8, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var bytes = 0
      while (bytes < 16) {
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.frameEnd.expect((bytes == 15).B)
          bytes += 1
        }
        dut.clock.step()
      }
    }
  }
}
