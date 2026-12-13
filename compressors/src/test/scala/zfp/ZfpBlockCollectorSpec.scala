/*
 * ReMoZ | zfp | ZfpBlockCollectorSpec
 *
 * - Produce reference-compatible full and partial blocks under stalls.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Locks zfp's nonstandard one-, two-, and three-value final-block padding. */
class ZfpBlockCollectorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpBlockCollector"

  private case class SourceBlock(
      frameId: Int,
      blockIndex: Int,
      values: Seq[BigInt],
      lastBlock: Boolean
  )

  private case class InputBeat(
      frameId: Int,
      blockIndex: Int,
      value: BigInt,
      blockStart: Boolean,
      blockEnd: Boolean,
      frameStart: Boolean,
      frameEnd: Boolean
  )

  it should "produce reference-compatible full and partial blocks under stalls" in {
    test(new ZfpBlockCollector) { dut =>
      val sourceBlocks = Seq(
        SourceBlock(21, 0, Seq(1, 2, 3, 4), lastBlock = false),
        SourceBlock(21, 1, Seq(7), lastBlock = true),
        SourceBlock(22, 0, Seq(10, 20), lastBlock = true),
        SourceBlock(23, 0, Seq(BigInt("ffffffff", 16), 0, 1), lastBlock = true)
      )
      val inputs = sourceBlocks.flatMap { block =>
        block.values.zipWithIndex.map { case (value, lane) =>
          InputBeat(
            block.frameId,
            block.blockIndex,
            value,
            blockStart = lane == 0,
            blockEnd = lane == block.values.size - 1,
            frameStart = block.blockIndex == 0 && lane == 0,
            frameEnd = block.lastBlock && lane == block.values.size - 1
          )
        }
      }
      val expected = Seq(
        (21, 0, 4, false, Seq[BigInt](1, 2, 3, 4)),
        (21, 1, 1, true, Seq.fill(4)(BigInt(7))),
        (22, 0, 2, true, Seq[BigInt](10, 20, 20, 10)),
        (23, 0, 3, true,
          Seq[BigInt](BigInt("ffffffff", 16), 0, 1, BigInt("ffffffff", 16)))
      )
      val observed = ArrayBuffer.empty[(Int, Int, Int, Boolean, Seq[BigInt])]
      val random = new Random(0x2f0c011)
      var inputIndex = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < expected.size && cycles < 2000) {
        if (!holding && inputIndex < inputs.size && random.nextBoolean()) holding = true
        if (holding) {
          val beat = inputs(inputIndex)
          dut.io.in.bits.sample.poke(beat.value.U)
          dut.io.in.bits.frameId.poke(beat.frameId.U)
          dut.io.in.bits.blockIndex.poke(beat.blockIndex.U)
          dut.io.in.bits.blockStart.poke(beat.blockStart.B)
          dut.io.in.bits.blockEnd.poke(beat.blockEnd.B)
          dut.io.in.bits.frameStart.poke(beat.frameStart.B)
          dut.io.in.bits.frameEnd.poke(beat.frameEnd.B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean

        if (outFire) {
          observed += ((
            dut.io.out.bits.tag.frameId.peek().litValue.toInt,
            dut.io.out.bits.tag.blockIndex.peek().litValue.toInt,
            dut.io.out.bits.tag.itemCount.peek().litValue.toInt,
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
            (0 until 4).map(lane => dut.io.out.bits.values(lane).peek().litValue)
          ))
        }

        dut.clock.step()
        if (inFire) {
          inputIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 2000, "collector did not drain")
      assert(inputIndex == inputs.size)
      assert(observed.toSeq == expected)
    }
  }
}
