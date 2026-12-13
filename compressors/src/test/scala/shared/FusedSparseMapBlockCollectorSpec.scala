/*
 * ReMoZ | experiments | FusedSparseMapBlockCollectorSpec
 *
 * - Emit canonical sparse and raw records.
 * - Select raw mode when byte costs tie.
 */

package modularhwcomp.experiments

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks sparse/raw selection, stable compaction, partial blocks, and stalls. */
class FusedSparseMapBlockCollectorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FusedSparseMapBlockCollector"

  private case class Expected(
      raw: Boolean,
      bitmap: Int,
      values: Seq[Int],
      itemCount: Int,
      last: Boolean)

  it should "emit canonical sparse and raw records" in {
    test(new FusedSparseMapBlockCollector(
      sampleBits = 16, maxBlockSize = 8)) { dut =>
      val blocks = Seq(
        Seq(0, 7, 0, 0, 9, 0, 0, 0),
        Seq(1, 2, 3, 4, 5),
        Seq(0, 6)
      )
      // Two 16-bit samples cost four bytes; bitmap plus one value costs three,
      // so the final partial block is sparse.
      val expected = Seq(
        Expected(false, 0x12, Seq(7, 9), 8, false),
        Expected(true, 0, Seq(1, 2, 3, 4, 5), 5, false),
        Expected(false, 0x02, Seq(6), 2, true)
      )
      val samples = blocks.zipWithIndex.flatMap { case (block, blockIndex) =>
        block.zipWithIndex.map { case (sample, sampleIndex) =>
          (sample, blockIndex, sampleIndex == 0,
            sampleIndex == block.size - 1,
            blockIndex == blocks.size - 1 && sampleIndex == block.size - 1)
        }
      }
      val observed = ArrayBuffer.empty[Expected]
      val random = new Random(0x5a4e3cL)
      var sendIndex = 0
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      while (observed.size < expected.size && cycles < 2000) {
        if (sendIndex < samples.size) {
          val (sample, blockIndex, blockStart, blockEnd, frameEnd) =
            samples(sendIndex)
          dut.io.in.bits.sample.poke(sample.U)
          dut.io.in.bits.frameId.poke(52.U)
          dut.io.in.bits.blockIndex.poke(blockIndex.U)
          dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
          dut.io.in.bits.frameEnd.poke(frameEnd.B)
          dut.io.in.bits.blockStart.poke(blockStart.B)
          dut.io.in.bits.blockEnd.poke(blockEnd.B)
          dut.io.in.valid.poke(true.B)
        } else dut.io.in.valid.poke(false.B)

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          val raw = dut.io.out.bits.raw.peek().litToBoolean
          val valueCount = dut.io.out.bits.valueCount.peek().litValue.toInt
          observed += Expected(
            raw,
            dut.io.out.bits.bitmap.peek().litValue.toInt,
            (0 until valueCount).map(index =>
              dut.io.out.bits.values(index).peek().litValue.toInt),
            dut.io.out.bits.tag.itemCount.peek().litValue.toInt,
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean
          )
        }
        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }

      assert(cycles < 2000)
      assert(sendIndex == samples.size)
      assert(observed.toSeq == expected)
    }
  }

  it should "select raw mode when byte costs tie" in {
    test(new FusedSparseMapBlockCollector(
      sampleBits = 8, maxBlockSize = 8)) { dut =>
      // Three raw bytes tie one bitmap byte plus two nonzero bytes.
      val values = Seq(0, 7, 9)
      dut.io.out.ready.poke(true.B)
      for ((sample, index) <- values.zipWithIndex) {
        dut.io.in.bits.sample.poke(sample.U)
        dut.io.in.bits.frameId.poke(6.U)
        dut.io.in.bits.blockIndex.poke(0.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
        dut.io.in.bits.blockStart.poke((index == 0).B)
        dut.io.in.bits.blockEnd.poke((index == values.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.raw.expect(true.B)
      dut.io.out.bits.bitmap.expect(0.U)
      dut.io.out.bits.valueCount.expect(3.U)
      values.zipWithIndex.foreach { case (sample, index) =>
        dut.io.out.bits.values(index).expect(sample.U)
      }
      dut.clock.step()
    }
  }

  it should "hold a completed record while the consumer stalls" in {
    test(new FusedSparseMapBlockCollector(
      sampleBits = 16, maxBlockSize = 8)) { dut =>
      dut.io.out.ready.poke(false.B)
      val values = Seq(0, 11, 0)
      for ((sample, index) <- values.zipWithIndex) {
        dut.io.in.bits.sample.poke(sample.U)
        dut.io.in.bits.frameId.poke(7.U)
        dut.io.in.bits.blockIndex.poke(3.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
        dut.io.in.bits.blockStart.poke((index == 0).B)
        dut.io.in.bits.blockEnd.poke((index == values.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      val held = (
        dut.io.out.bits.raw.peek().litToBoolean,
        dut.io.out.bits.bitmap.peek().litValue,
        dut.io.out.bits.valueCount.peek().litValue,
        dut.io.out.bits.values(0).peek().litValue)
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      assert((
        dut.io.out.bits.raw.peek().litToBoolean,
        dut.io.out.bits.bitmap.peek().litValue,
        dut.io.out.bits.valueCount.peek().litValue,
        dut.io.out.bits.values(0).peek().litValue) == held)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
