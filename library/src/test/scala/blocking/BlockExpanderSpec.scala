/*
 * ReMoZ | blocking | BlockExpanderSpec
 *
 * - Expand full and partial blocks with exact frame markers under stalls.
 */

package modularhwcomp.blocking

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies that valid lanes become scalar beats without emitting block padding. */
class BlockExpanderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockExpander"

  it should "expand full and partial blocks with exact frame markers under stalls" in {
    test(new BlockExpander(sampleBits = 16, maxBlockSize = 4)) { dut =>
      val blocks = Seq(
        (0, 4, false, Seq(10, 20, 30, 40)),
        (1, 2, true, Seq(50, 60, 999, 999))
      )
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val random = new Random(0xe8a9d)
      var blockIndex = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < 6 && cycles < 1000) {
        if (!holding && blockIndex < blocks.size && random.nextBoolean()) holding = true
        if (holding) {
          val (index, count, last, samples) = blocks(blockIndex)
          dut.io.in.bits.tag.frameId.poke(91.U)
          dut.io.in.bits.tag.blockIndex.poke(index.U)
          dut.io.in.bits.tag.itemCount.poke(count.U)
          dut.io.in.bits.tag.lastBlock.poke(last.B)
          samples.zipWithIndex.foreach { case (sample, lane) =>
            dut.io.in.bits.samples(lane).poke(sample.U)
          }
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ((
            dut.io.out.bits.samples(0).peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }

        dut.clock.step()
        if (inFire) {
          blockIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(observed.map(_._1).toSeq == Seq(10, 20, 30, 40, 50, 60))
      assert(observed.zipWithIndex.forall { case ((_, start, _), index) => start == (index == 0) })
      assert(observed.zipWithIndex.forall { case ((_, _, end), index) => end == (index == 5) })
    }
  }
}
