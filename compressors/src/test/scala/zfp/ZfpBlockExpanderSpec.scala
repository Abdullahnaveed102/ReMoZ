/*
 * ReMoZ | zfp | ZfpBlockExpanderSpec
 *
 * - Emit exactly itemCount samples and never expose padded lanes.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks padding removal, repeated-frame markers, and output backpressure. */
class ZfpBlockExpanderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpBlockExpander"

  private case class Block(
      frameId: Int,
      blockIndex: Int,
      itemCount: Int,
      lastBlock: Boolean,
      values: Seq[BigInt]
  )

  it should "emit exactly itemCount samples and never expose padded lanes" in {
    test(new ZfpBlockExpander) { dut =>
      val blocks = Seq(
        Block(31, 0, 4, lastBlock = false, Seq(1, 2, 3, 4)),
        Block(31, 1, 1, lastBlock = true, Seq(7, 7, 7, 7)),
        Block(32, 0, 2, lastBlock = true, Seq(10, 20, 20, 10)),
        Block(33, 0, 3, lastBlock = true, Seq(8, 9, 10, 8))
      )
      val expected = Seq(
        (BigInt(1), true, false),
        (BigInt(2), false, false),
        (BigInt(3), false, false),
        (BigInt(4), false, false),
        (BigInt(7), false, true),
        (BigInt(10), true, false),
        (BigInt(20), false, true),
        (BigInt(8), true, false),
        (BigInt(9), false, false),
        (BigInt(10), false, true)
      )
      val observed = ArrayBuffer.empty[(BigInt, Boolean, Boolean)]
      val random = new Random(0x2f0e0a)
      var blockIndex = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < expected.size && cycles < 2000) {
        if (!holding && blockIndex < blocks.size && random.nextBoolean()) holding = true
        if (holding) {
          val block = blocks(blockIndex)
          dut.io.in.bits.tag.frameId.poke(block.frameId.U)
          dut.io.in.bits.tag.blockIndex.poke(block.blockIndex.U)
          dut.io.in.bits.tag.itemCount.poke(block.itemCount.U)
          dut.io.in.bits.tag.lastBlock.poke(block.lastBlock.B)
          for (lane <- 0 until 4) dut.io.in.bits.values(lane).poke(block.values(lane).U)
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
          dut.io.out.bits.nSamples.expect(1.U)
          observed += ((
            dut.io.out.bits.samples(0).peek().litValue,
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

      assert(cycles < 2000, "expander did not drain")
      assert(blockIndex == blocks.size)
      assert(observed.toSeq == expected)
    }
  }
}
