/*
 * ReMoZ | experiments | FusedBlockMinMaxCollectorSpec
 *
 * - Emit exact unsigned min/max records for full and partial blocks.
 * - Use signed ordering when selected and hold a completed record.
 */

package modularhwcomp.experiments

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks full/partial blocks, exact ordering, padding, and output reservation. */
class FusedBlockMinMaxCollectorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FusedBlockMinMaxCollector"

  private case class Input(
      sample: Int,
      blockIndex: Int,
      frameStart: Boolean,
      frameEnd: Boolean,
      blockStart: Boolean,
      blockEnd: Boolean
  )

  it should "emit exact unsigned min/max records for full and partial blocks" in {
    test(new FusedBlockMinMaxCollector(
      sampleBits = 16, maxBlockSize = 4, signedData = false
    )) { dut =>
      val inputs = Seq(
        Input(65535, 0, true, false, true, false),
        Input(32768, 0, false, false, false, false),
        Input(0, 0, false, false, false, false),
        Input(9, 0, false, false, false, true),
        Input(40000, 1, false, false, true, false),
        Input(39999, 1, false, true, false, true)
      )
      val observed = ArrayBuffer.empty[(Int, Int, Boolean, Seq[Int], Int, Int)]
      val random = new Random(0xf053dL)
      var sendIndex = 0
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      while (observed.size < 2 && cycles < 1000) {
        if (sendIndex < inputs.size) {
          val value = inputs(sendIndex)
          dut.io.in.bits.sample.poke(value.sample.U)
          dut.io.in.bits.frameId.poke(23.U)
          dut.io.in.bits.blockIndex.poke(value.blockIndex.U)
          dut.io.in.bits.frameStart.poke(value.frameStart.B)
          dut.io.in.bits.frameEnd.poke(value.frameEnd.B)
          dut.io.in.bits.blockStart.poke(value.blockStart.B)
          dut.io.in.bits.blockEnd.poke(value.blockEnd.B)
          dut.io.in.valid.poke(true.B)
        } else dut.io.in.valid.poke(false.B)

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ((
            dut.io.out.bits.tag.blockIndex.peek().litValue.toInt,
            dut.io.out.bits.tag.itemCount.peek().litValue.toInt,
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
            (0 until 4).map(index =>
              dut.io.out.bits.samples(index).peek().litValue.toInt),
            dut.io.out.bits.min.peek().litValue.toInt,
            dut.io.out.bits.max.peek().litValue.toInt
          ))
        }
        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }

      assert(cycles < 1000)
      assert(observed.toSeq == Seq(
        (0, 4, false, Seq(65535, 32768, 0, 9), 0, 65535),
        (1, 2, true, Seq(40000, 39999, 0, 0), 39999, 40000)
      ))
    }
  }

  it should "use signed ordering when selected and hold a completed record" in {
    test(new FusedBlockMinMaxCollector(
      sampleBits = 8, maxBlockSize = 4, signedData = true
    )) { dut =>
      val values = Seq(0xff, 0x7f, 0x80)
      dut.io.out.ready.poke(false.B)
      for ((value, index) <- values.zipWithIndex) {
        dut.io.in.bits.sample.poke(value.U)
        dut.io.in.bits.frameId.poke(4.U)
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
      dut.io.out.bits.min.expect(0x80.U)
      dut.io.out.bits.max.expect(0x7f.U)
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.min.expect(0x80.U)
      dut.io.out.bits.max.expect(0x7f.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
