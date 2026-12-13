/*
 * ReMoZ | zfp | ZfpInt32FileSpec
 *
 * - Write the exact two-word C file for seven zero samples.
 * - Reject counts beyond the block-tag index range and recover.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Shared-header/body reservoir alignment and complete C storage words. */
class ZfpInt32FileWriterSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpInt32FileWriter"

  it should "write the exact two-word C file for seven zero samples" in {
    test(new ZfpInt32FileWriter) { dut =>
      val expected = Seq(
        (BigInt("000000600570667a", 16), 64, true, false),
        (BigInt("0000000088000000", 16), 44, false, true)
      )
      val observed = ArrayBuffer.empty[(BigInt, Int, Boolean, Boolean)]
      val random = new Random(0x7f1901)

      dut.io.cfg.bits.frameId.poke(31.U)
      dut.io.cfg.bits.sourceItemCount.poke(7.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var block = 0
      var cycles = 0
      while (observed.size < expected.size && cycles < 1000) {
        if (block < 2) {
          dut.io.in.bits.tag.frameId.poke(31.U)
          dut.io.in.bits.tag.blockIndex.poke(block.U)
          dut.io.in.bits.tag.itemCount.poke((if (block == 0) 4 else 3).U)
          dut.io.in.bits.tag.lastBlock.poke((block == 1).B)
          dut.io.in.bits.precisionCode.poke(0.U)
          dut.io.in.bits.payload.poke(0.U)
          dut.io.in.bits.payloadBitCount.poke(1.U)
          dut.io.in.valid.poke(true.B)
        } else dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(random.nextBoolean().B)
        dut.io.error.valid.expect(false.B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += ((
            dut.io.out.bits.data.peek().litValue,
            dut.io.out.bits.validBits.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        if (inFire) block += 1
        cycles += 1
      }
      assert(cycles < 1000 && block == 2)
      assert(observed.toSeq == expected)
    }
  }

  it should "reject counts beyond the block-tag index range and recover" in {
    test(new ZfpInt32FileWriter) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.cfg.bits.frameId.poke(36.U)
      dut.io.cfg.bits.sourceItemCount.poke(
        (modularhwcomp.protocol.ZfpInt32FileFormat.MaxHardwareItems + 1).U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)

      dut.io.cfg.bits.frameId.poke(37.U)
      dut.io.cfg.bits.sourceItemCount.poke(7.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}

class ZfpInt32FileReaderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpInt32FileReader"

  private def command(dut: ZfpInt32FileReader, frameId: Int): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendWord(
      dut: ZfpInt32FileReader,
      data: BigInt,
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.in.bits.data.poke(data.U)
    dut.io.in.bits.validBits.poke(64.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "parse the C file header and both implicit zero records" in {
    test(new ZfpInt32FileReader) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.header.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)
      command(dut, 32)
      sendWord(dut, BigInt("000000600570667a", 16), start = true, end = false)
      sendWord(dut, BigInt("0000000088000000", 16), start = false, end = true)

      var headerCount = BigInt(-1)
      val records = ArrayBuffer.empty[(Int, Int, Boolean, Int)]
      var cycles = 0
      while (records.size < 2 && cycles < 1000) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.header.valid.peek().litToBoolean)
          headerCount = dut.io.header.bits.sourceItemCount.peek().litValue
        if (dut.io.out.valid.peek().litToBoolean) {
          records += ((
            dut.io.out.bits.tag.blockIndex.peek().litValue.toInt,
            dut.io.out.bits.tag.itemCount.peek().litValue.toInt,
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
            dut.io.out.bits.payloadBitCount.peek().litValue.toInt
          ))
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1000)
      assert(headerCount == 7)
      assert(records.toSeq == Seq((0, 4, false, 1), (1, 3, true, 1)))
    }
  }

  it should "reject corrupt headers and nonzero terminal padding then recover" in {
    test(new ZfpInt32FileReader) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.header.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)

      def awaitError(): Unit = {
        var cycles = 0
        while (!dut.io.error.valid.peek().litToBoolean && cycles < 1000) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 1000)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        dut.clock.step()
      }

      command(dut, 33)
      sendWord(dut, BigInt("000000600570667b", 16), start = true, end = false)
      sendWord(dut, BigInt("0000000088000000", 16), start = false, end = true)
      awaitError()

      command(dut, 34)
      sendWord(dut, BigInt("000000600570667a", 16), start = true, end = false)
      sendWord(
        dut,
        BigInt("0000100088000000", 16),
        start = false,
        end = true
      )
      awaitError()

      command(dut, 35)
      sendWord(dut, BigInt("000000600570667a", 16), start = true, end = false)
      sendWord(dut, BigInt("0000000088000000", 16), start = false, end = true)
      var sawHeader = false
      var sawFinal = false
      var cycles = 0
      while (!sawFinal && cycles < 1000) {
        if (dut.io.header.valid.peek().litToBoolean) sawHeader = true
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean) sawFinal = true
        dut.clock.step()
        cycles += 1
      }
      assert(sawHeader && sawFinal)
    }
  }
}
