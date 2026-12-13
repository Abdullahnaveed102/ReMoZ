/*
 * ReMoZ | blocking | BlockCollectorSpec
 *
 * Check block boundaries under backpressure.
 * - Exercise full and short blocks, including the last sample of each block.
 * - Check the valid count and padding on each accepted output.
 */

package modularhwcomp.blocking

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks complete-block storage, actual counts, zeroed padding, and output stalls. */
class BlockCollectorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockCollector"

  private case class Input(
      sample: Int,
      blockIndex: Int,
      frameStart: Boolean,
      frameEnd: Boolean,
      blockStart: Boolean,
      blockEnd: Boolean
  )

  it should "collect a full block and a short final block" in {
    test(new BlockCollector(sampleBits = 16, maxBlockSize = 4)) { dut =>
      val inputs = Seq(
        Input(10, 0, true, false, true, false),
        Input(20, 0, false, false, false, false),
        Input(30, 0, false, false, false, false),
        Input(40, 0, false, false, false, true),
        Input(50, 1, false, false, true, false),
        Input(60, 1, false, true, false, true)
      )
      val observed = ArrayBuffer.empty[(Int, Int, Boolean, Seq[Int])]
      val random = new Random(0xc011ec7)
      var sendIndex = 0
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < 2 && cycles < 1000) {
        if (sendIndex < inputs.size) {
          val input = inputs(sendIndex)
          dut.io.in.bits.sample.poke(input.sample.U)
          dut.io.in.bits.frameId.poke(17.U)
          dut.io.in.bits.blockIndex.poke(input.blockIndex.U)
          dut.io.in.bits.frameStart.poke(input.frameStart.B)
          dut.io.in.bits.frameEnd.poke(input.frameEnd.B)
          dut.io.in.bits.blockStart.poke(input.blockStart.B)
          dut.io.in.bits.blockEnd.poke(input.blockEnd.B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          val count = dut.io.out.bits.tag.itemCount.peek().litValue.toInt
          observed += ((
            dut.io.out.bits.tag.blockIndex.peek().litValue.toInt,
            count,
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
            (0 until 4).map(index => dut.io.out.bits.samples(index).peek().litValue.toInt)
          ))
        }

        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }

      assert(observed.toSeq == Seq(
        (0, 4, false, Seq(10, 20, 30, 40)),
        (1, 2, true, Seq(50, 60, 0, 0))
      ))
    }
  }
}
