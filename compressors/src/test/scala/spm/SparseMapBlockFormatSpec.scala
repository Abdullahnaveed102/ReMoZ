/*
 * ReMoZ | spm | SparseMapBlockFormatSpec
 *
 * - Serialize sparse and raw records exactly under output stalls.
 * - Reject bitmap padding and premature sparse values.
 */

package modularhwcomp.formats.sparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Exercises exact raw/sparse bytes and malformed bitmap rejection. */
class SparseMapBlockFormatSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SparseMap block format"

  it should "serialize sparse and raw records exactly under output stalls" in {
    test(new SparseMapBlockSerializer(sampleBits = 16, maxBlockSize = 8)) { dut =>
      val expected = Seq(
        1, 5, 0x09, 0x34, 0x12, 0xcd, 0xab,
        0, 3, 1, 0, 2, 0, 3, 0
      )
      val observed = ArrayBuffer.empty[(Int, Boolean)]
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      def pokeRecord(
          blockIndex: Int,
          count: Int,
          last: Boolean,
          raw: Boolean,
          bitmap: Int,
          values: Seq[Int]
      ): Unit = {
        dut.io.in.bits.tag.frameId.poke(31.U)
        dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
        dut.io.in.bits.tag.itemCount.poke(count.U)
        dut.io.in.bits.tag.lastBlock.poke(last.B)
        dut.io.in.bits.raw.poke(raw.B)
        dut.io.in.bits.bitmap.poke(bitmap.U)
        dut.io.in.bits.valueCount.poke(values.size.U)
        for (index <- dut.io.in.bits.values.indices) {
          dut.io.in.bits.values(index).poke(values.lift(index).getOrElse(0).U)
        }
      }

      var nextRecord = 0
      var cycles = 0
      while (observed.size < expected.size && cycles < 1000) {
        if (nextRecord < 2) {
          if (nextRecord == 0) {
            pokeRecord(0, 5, last = false, raw = false, bitmap = 0x09,
              values = Seq(0x1234, 0xabcd))
          } else {
            pokeRecord(1, 3, last = true, raw = true, bitmap = 0,
              values = Seq(1, 2, 3))
          }
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke((cycles % 3 != 1).B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        if (inFire) nextRecord += 1
        cycles += 1
      }
      assert(cycles < 1000)
      assert(observed.map(_._1).toSeq == expected)
      assert(observed.last._2 && observed.dropRight(1).forall(!_._2))
    }
  }

  it should "reject bitmap padding and premature sparse values" in {
    test(new SparseMapBlockParser(sampleBits = 16, maxBlockSize = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(32.U)
      dut.io.cfg.bits.blockSize.poke(8.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val bytes = Seq(1, 3, 0x80)
      bytes.zipWithIndex.foreach { case (value, index) =>
        dut.io.in.bits.data.poke(value.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke(false.B)
        dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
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
}
