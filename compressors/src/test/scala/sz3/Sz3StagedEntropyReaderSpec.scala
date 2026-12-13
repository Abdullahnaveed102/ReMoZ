/*
 * ReMoZ | sz3 | Sz3StagedEntropyReaderSpec
 *
 * - Recover descriptor, raw bytes, and the exact index frame.
 * - Reject nonzero entropy padding and recover for the next frame.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.ByteBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exercises staged parsing through tree recovery and padding-aware decoding. */
class Sz3StagedEntropyReaderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3StagedEntropyReader"

  private val alpha = BigInt("3ff0000000000000", 16)
  private val beta = BigInt("4000000000000000", 16)
  private val errorBound = BigInt("3f50624dd2f1a9fc", 16)
  private val unpredictable = Seq(0x78, 0x56, 0x34, 0x12)
  private val expectedIndices = Seq(10, 11, 10, 10)

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  private val treeBytes =
    le(10, 4) ++
      Seq(0, 0, 0, 3) ++
      Seq(0, 0, 0, 1) ++
      Seq(0) ++
      Seq(1, 0, 0) ++
      Seq(2, 0, 0) ++
      le(0, 4) ++ le(0, 4) ++ le(1, 4) ++
      Seq(0, 1, 1)

  private def staged(entropyByte: Int): Seq[Int] =
    le(4, 8) ++ le(4, 4) ++ le(0, 4) ++ le(0, 4) ++
      le(8, 8) ++ le(alpha, 8) ++ le(beta, 8) ++ Seq(2) ++
      le(errorBound, 8) ++ le(32768, 4) ++ le(1, 8) ++
      unpredictable ++ treeBytes ++ le(4, 8) ++ le(1, 8) ++
      Seq(entropyByte)

  private def driveByte(
      bits: ByteBeat,
      data: Seq[Int],
      index: Int
  ): Unit = {
    bits.data.poke(data.lift(index).getOrElse(0).U)
    bits.nBytes.poke(1.U)
    bits.frameStart.poke((index == 0).B)
    bits.frameEnd.poke((index == data.size - 1).B)
  }

  it should "recover descriptor, raw bytes, and the exact index frame" in {
    test(new Sz3StagedEntropyReader(16, 4, 4, 16, 256)) { dut =>
      val random = new Random(0x535245)
      val data = staged(0x40) // 0, 1, 0, 0 followed by zero padding.
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(false.B)
      dut.io.unpredictable.ready.poke(false.B)
      dut.io.index.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(41.U)
      dut.io.cfg.bits.stagedByteCount.poke(data.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var send = 0
      while (send < data.size) {
        dut.io.in.valid.poke(true.B)
        driveByte(dut.io.in.bits, data, send)
        val fire = dut.io.in.ready.peek().litToBoolean
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (fire) send += 1
      }
      dut.io.in.valid.poke(false.B)

      var sawDescriptor = false
      val rawObserved = ArrayBuffer.empty[Int]
      val indexObserved =
        ArrayBuffer.empty[(Int, Boolean, Boolean)]
      var cycles = 0
      while ((!sawDescriptor ||
          rawObserved.size < unpredictable.size ||
          indexObserved.size < expectedIndices.size) &&
          cycles < 2000) {
        val descriptorReady = random.nextBoolean()
        val rawReady = random.nextBoolean()
        val indexReady = random.nextBoolean()
        dut.io.descriptor.ready.poke(descriptorReady.B)
        dut.io.unpredictable.ready.poke(rawReady.B)
        dut.io.index.ready.poke(indexReady.B)
        dut.io.error.valid.expect(false.B)

        if (dut.io.descriptor.valid.peek().litToBoolean &&
            descriptorReady) {
          dut.io.descriptor.bits.frameId.expect(41.U)
          dut.io.descriptor.bits.sampleCount.expect(4.U)
          dut.io.descriptor.bits.treeByteCount.expect(treeBytes.size.U)
          dut.io.descriptor.bits.entropyByteCount.expect(1.U)
          sawDescriptor = true
        }
        if (dut.io.unpredictable.valid.peek().litToBoolean &&
            rawReady) {
          rawObserved +=
            dut.io.unpredictable.bits.data.peek().litValue.toInt
        }
        if (dut.io.index.valid.peek().litToBoolean && indexReady) {
          indexObserved += ((
            dut.io.index.bits.quantIndex.peek().litValue.toInt,
            dut.io.index.bits.frameStart.peek().litToBoolean,
            dut.io.index.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        cycles += 1
      }

      assert(cycles < 2000)
      assert(sawDescriptor)
      assert(rawObserved.toSeq == unpredictable)
      assert(indexObserved.map(_._1).toSeq == expectedIndices)
      assert(indexObserved.zipWithIndex.forall {
        case ((_, start, end), index) =>
          start == (index == 0) &&
            end == (index == expectedIndices.size - 1)
      })
    }
  }

  it should "reject nonzero entropy padding and recover for the next frame" in {
    test(new Sz3StagedEntropyReader(16, 4, 4, 16, 256)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.unpredictable.ready.poke(true.B)
      dut.io.index.ready.poke(true.B)

      def runInput(data: Seq[Int], frameId: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.stagedByteCount.poke(data.size.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        var send = 0
        while (send < data.size) {
          dut.io.in.valid.poke(true.B)
          driveByte(dut.io.in.bits, data, send)
          val fire = dut.io.in.ready.peek().litToBoolean
          dut.clock.step()
          if (fire) send += 1
        }
        dut.io.in.valid.poke(false.B)
      }

      runInput(staged(0x41), 50)
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 1000) {
        if (dut.io.error.valid.peek().litToBoolean) sawError = true
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)
      dut.clock.step(2)

      runInput(staged(0x40), 51)
      val recovered = ArrayBuffer.empty[Int]
      cycles = 0
      while (recovered.size < expectedIndices.size && cycles < 1000) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.index.valid.peek().litToBoolean) {
          recovered +=
            dut.io.index.bits.quantIndex.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(recovered.toSeq == expectedIndices)
    }
  }
}
