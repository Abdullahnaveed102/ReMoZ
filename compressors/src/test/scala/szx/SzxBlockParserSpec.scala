/*
 * ReMoZ | szx | SzxBlockParserSpec
 *
 * - Parse constant and variable records with independent stalls.
 * - Reject an unknown block tag before producing output.
 */

package modularhwcomp.formats.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.pokeByteBeat
import modularhwcomp.testutil.SzxSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies exact record recovery plus malformed-tag handling. */
class SzxBlockParserSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxBlockParser"

  it should "parse constant and variable records with independent stalls" in {
    test(new SzxBlockParser(sampleBits = 8, maxBlockSize = 4)) { dut =>
      val first = SzxSimpleIntGolden.block(Seq.fill(4)(BigInt(7)))
      val second = SzxSimpleIntGolden.block(Seq[BigInt](11, 12, 25))
      val bytes = first ++ second
      val observed = ArrayBuffer.empty[(Int, Int, Boolean, BigInt, Int, Int, BigInt)]
      val random = new Random(0xfa25e)

      dut.io.cfg.bits.frameId.poke(12.U)
      dut.io.cfg.bits.blockSize.poke(4.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var index = 0
      var holding = false
      var cycles = 0
      while (observed.size < 2 && cycles < 2000) {
        if (!holding && index < bytes.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeByteBeat(dut.io.in.bits, bytes(index), 1, start = false,
            end = index == bytes.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ((
            dut.io.out.bits.tag.blockIndex.peek().litValue.toInt,
            dut.io.out.bits.tag.itemCount.peek().litValue.toInt,
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
            dut.io.out.bits.base.peek().litValue,
            dut.io.out.bits.bitWidth.peek().litValue.toInt,
            dut.io.out.bits.nBytes.peek().litValue.toInt,
            dut.io.out.bits.payload.peek().litValue
          ))
        }

        dut.clock.step()
        if (inFire) {
          index += 1
          holding = false
        }
        cycles += 1
      }

      assert(observed.toSeq == Seq(
        (0, 4, false, BigInt(7), 0, 0, BigInt(0)),
        (1, 3, true, BigInt(11), 4, 2, BigInt("e10", 16))
      ))
      assert(!dut.io.error.valid.peek().litToBoolean)
    }
  }

  it should "reject an unknown block tag before producing output" in {
    test(new SzxBlockParser(sampleBits = 32, maxBlockSize = 8)) { dut =>
      dut.io.cfg.bits.frameId.poke(3.U)
      dut.io.cfg.bits.blockSize.poke(8.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      pokeByteBeat(dut.io.in.bits, 2, 1, start = false, end = false)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject a short block that is not marked as the final block" in {
    test(new SzxBlockParser(sampleBits = 8, maxBlockSize = 4)) { dut =>
      val bytes = SzxSimpleIntGolden.block(Seq.fill(3)(BigInt(7)))
      dut.io.cfg.bits.frameId.poke(4.U)
      dut.io.cfg.bits.blockSize.poke(4.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      bytes.foreach { value =>
        pokeByteBeat(dut.io.in.bits, value, 1, start = false, end = false)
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

  it should "reject nonzero padding above the declared payload bits" in {
    test(new SzxBlockParser(sampleBits = 8, maxBlockSize = 4)) { dut =>
      // tag=variable, len=3, base=0, width=1, then a corrupt high padding bit.
      val bytes = Seq(1, 3, 0, 0, 0, 0, 1, 0x82)
      dut.io.cfg.bits.frameId.poke(5.U)
      dut.io.cfg.bits.blockSize.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      bytes.zipWithIndex.foreach { case (value, index) =>
        pokeByteBeat(dut.io.in.bits, value, 1, start = false, end = index == bytes.size - 1)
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
  it should "parse a full 64-value 32-bit payload and clear stale state on reuse" in {
    test(new SzxBlockParser(sampleBits = 32, maxBlockSize = 64)) { dut =>
      def configure(frameId: Int, blockSize: Int): Unit = {
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.blockSize.poke(blockSize.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def send(bytes: Seq[Int]): Unit = {
        bytes.zipWithIndex.foreach { case (value, index) =>
          pokeByteBeat(dut.io.in.bits, value, 1, start = false,
            end = index == bytes.size - 1)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
      }

      val fullValues = Seq.tabulate[BigInt](64) { index =>
        if (index == 63) BigInt("ffffffff", 16) else BigInt(index)
      }
      val fullRecord = SzxSimpleIntGolden.block(fullValues)
      val expectedPayload = fullRecord.drop(7).zipWithIndex.foldLeft(BigInt(0)) {
        case (packed, (value, index)) => packed | (BigInt(value) << (8 * index))
      }

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      configure(frameId = 20, blockSize = 64)
      send(fullRecord)

      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.tag.frameId.expect(20.U)
      dut.io.out.bits.tag.itemCount.expect(64.U)
      dut.io.out.bits.tag.lastBlock.expect(true.B)
      dut.io.out.bits.base.expect(0.U)
      dut.io.out.bits.bitWidth.expect(32.U)
      dut.io.out.bits.nBits.expect(2048.U)
      dut.io.out.bits.nBytes.expect(256.U)
      dut.io.out.bits.payload.expect(expectedPayload.U)
      dut.clock.step(3)
      dut.io.out.bits.payload.expect(expectedPayload.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      configure(frameId = 21, blockSize = 1)
      send(SzxSimpleIntGolden.block(Seq(BigInt(9))))
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.tag.frameId.expect(21.U)
      dut.io.out.bits.tag.itemCount.expect(1.U)
      dut.io.out.bits.base.expect(9.U)
      dut.io.out.bits.bitWidth.expect(0.U)
      dut.io.out.bits.nBits.expect(0.U)
      dut.io.out.bits.nBytes.expect(0.U)
      dut.io.out.bits.payload.expect(0.U)
      dut.io.error.valid.expect(false.B)
    }
  }
}
