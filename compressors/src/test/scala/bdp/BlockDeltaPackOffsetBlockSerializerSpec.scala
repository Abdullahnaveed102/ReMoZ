/*
 * ReMoZ | bdp | BlockDeltaPackOffsetBlockSerializerSpec
 *
 * - Stream the exact record and hold bytes through backpressure.
 * - Suppress payload bytes for a constant block.
 */

package modularhwcomp.formats.blockdeltapack

import chisel3._
import chiseltest._
import modularhwcomp.testutil.BlockDeltaPackGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Proves the selected streaming writer is byte-identical to packed BDP1. */
class BlockDeltaPackOffsetBlockSerializerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockDeltaPackOffsetBlockSerializer"

  it should "stream the exact record and hold bytes through backpressure" in {
    test(new BlockDeltaPackOffsetBlockSerializer(
      sampleBits = 16, maxBlockSize = 8)) { dut =>
      val expected = BlockDeltaPackGolden.block(
        Seq[BigInt](100, 104, 97, 97), 16)
      val observed = ArrayBuffer.empty[(Int, Boolean)]

      dut.io.in.bits.tag.frameId.poke(61.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(4.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke(100.U)
      dut.io.in.bits.bitWidth.poke(4.U)
      Seq(0, 8, 13, 0, 0, 0, 0, 0).zipWithIndex.foreach {
        case (code, index) => dut.io.in.bits.offsets(index).poke(code.U)
      }
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)

      var accepted = false
      var cycles = 0
      while (observed.size < expected.size && cycles < 1000) {
        dut.io.out.ready.poke((cycles % 4 != 2).B)
        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        if (inputFire) {
          accepted = true
          dut.io.in.valid.poke(false.B)
        }
        cycles += 1
      }
      assert(accepted && observed.map(_._1).toSeq == expected)
      assert(observed.last._2 && observed.dropRight(1).forall(!_._2))
    }
  }

  it should "suppress payload bytes for a constant block" in {
    test(new BlockDeltaPackOffsetBlockSerializer(
      sampleBits = 16, maxBlockSize = 8)) { dut =>
      val expected = BlockDeltaPackGolden.block(Seq.fill(5)(BigInt(42)), 16)
      val observed = ArrayBuffer.empty[Int]
      dut.io.in.bits.tag.frameId.poke(62.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(5.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke(42.U)
      dut.io.in.bits.bitWidth.poke(0.U)
      dut.io.in.bits.offsets.foreach(_.poke(0.U))
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      while (observed.size < expected.size) {
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        if (dut.io.in.ready.peek().litToBoolean) dut.io.in.valid.poke(false.B)
      }
      assert(observed.toSeq == expected)
    }
  }
}
