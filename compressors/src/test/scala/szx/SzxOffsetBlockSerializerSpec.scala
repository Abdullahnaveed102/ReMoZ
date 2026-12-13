/*
 * ReMoZ | szx | SzxOffsetBlockSerializerSpec
 *
 * - Stream an exact variable-width record through output stalls.
 * - End a constant record on the final base byte.
 */

package modularhwcomp.formats.szx

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies direct SZx records without an intermediate wide payload. */
class SzxOffsetBlockSerializerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxOffsetBlockSerializer"

  private def drive(
      dut: SzxOffsetBlockSerializer,
      offsets: Seq[Int],
      count: Int,
      width: Int,
      base: Int
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(9.U)
    dut.io.in.bits.tag.blockIndex.poke(0.U)
    dut.io.in.bits.tag.itemCount.poke(count.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    dut.io.in.bits.base.poke(base.U)
    dut.io.in.bits.bitWidth.poke(width.U)
    for (index <- 0 until dut.maxBlockSize) {
      dut.io.in.bits.offsets(index).poke(offsets(index).U)
    }
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "stream an exact variable-width record through output stalls" in {
    test(new SzxOffsetBlockSerializer(sampleBits = 8, maxBlockSize = 4)) {
      dut =>
        val expected = Seq(1, 4, 10, 0, 0, 0, 2, 0xe4)
        val observed = ArrayBuffer.empty[Int]
        val random = new Random(0x5a58)

        dut.io.out.ready.poke(false.B)
        drive(dut, Seq(0, 1, 2, 3), count = 4, width = 2, base = 10)

        var cycles = 0
        while (observed.size < expected.size && cycles < 500) {
          dut.io.out.ready.poke(random.nextBoolean().B)
          if (dut.io.out.valid.peek().litToBoolean &&
              dut.io.out.ready.peek().litToBoolean) {
            observed += dut.io.out.bits.data.peek().litValue.toInt
            if (observed.size == expected.size) {
              dut.io.out.bits.frameEnd.expect(true.B)
            } else {
              dut.io.out.bits.frameEnd.expect(false.B)
            }
          }
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 500)
        assert(observed.toSeq == expected)
    }
  }

  it should "end a constant record on the final base byte" in {
    test(new SzxOffsetBlockSerializer(sampleBits = 8, maxBlockSize = 4)) {
      dut =>
        val expected = Seq(0, 4, 77, 0, 0, 0)
        val observed = ArrayBuffer.empty[Int]
        dut.io.out.ready.poke(true.B)
        drive(dut, Seq(0, 0, 0, 0), count = 4, width = 0, base = 77)

        while (observed.size < expected.size) {
          if (dut.io.out.valid.peek().litToBoolean) {
            observed += dut.io.out.bits.data.peek().litValue.toInt
            dut.io.out.bits.frameEnd.expect(
              (observed.size == expected.size).B
            )
          }
          dut.clock.step()
        }
        assert(observed.toSeq == expected)
    }
  }
}
