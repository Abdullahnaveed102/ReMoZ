/*
 * ReMoZ | streamvbyte | StreamVByteEncodedGroupSplitterSpec
 *
 * - Hold the data branch after the key branch consumes first.
 * - Deliver repeated records once to each independently stalled branch.
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Ensures independently stalled branches consume every record exactly once. */
class StreamVByteEncodedGroupSplitterSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteEncodedGroupSplitter"

  private def pokeRecord(
      dut: StreamVByteEncodedGroupSplitter,
      key: Int,
      payload: BigInt,
      index: Int,
      total: Int
  ): Unit = {
    dut.io.in.bits.key.poke(key.U)
    dut.io.in.bits.payload.poke(payload.U)
    dut.io.in.bits.nBytes.poke(4.U)
    dut.io.in.bits.nValues.poke(4.U)
    dut.io.in.bits.frameStart.poke((index == 0).B)
    dut.io.in.bits.frameEnd.poke((index == total - 1).B)
  }

  it should "hold the data branch after the key branch consumes first" in {
    test(new StreamVByteEncodedGroupSplitter) { dut =>
      dut.io.key.ready.poke(true.B)
      dut.io.data.ready.poke(false.B)
      pokeRecord(dut, key = 0xe4, payload = BigInt("deadbeef", 16), index = 0, total = 1)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.key.valid.expect(true.B)
      dut.io.data.valid.expect(true.B)
      dut.clock.step()

      dut.io.key.valid.expect(false.B)
      dut.io.data.valid.expect(true.B)
      dut.io.data.bits.payload.expect(BigInt("deadbeef", 16).U)
      dut.io.in.ready.expect(false.B)
      dut.clock.step(2)

      dut.io.data.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "deliver repeated records once to each independently stalled branch" in {
    test(new StreamVByteEncodedGroupSplitter) { dut =>
      val records = (0 until 7).map(index =>
        (0x10 + index, BigInt(index + 1) << (8 * index)))
      val keys = ArrayBuffer.empty[Int]
      val payloads = ArrayBuffer.empty[BigInt]
      val random = new Random(0x53504c54L)
      var sendIndex = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.key.ready.poke(false.B)
      dut.io.data.ready.poke(false.B)

      while ((keys.size < records.size || payloads.size < records.size) && cycles < 4000) {
        if (!holding && sendIndex < records.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeRecord(dut, records(sendIndex)._1, records(sendIndex)._2,
            sendIndex, records.size)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.key.ready.poke(random.nextBoolean().B)
        dut.io.data.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.key.valid.peek().litToBoolean &&
            dut.io.key.ready.peek().litToBoolean) {
          keys += dut.io.key.bits.key.peek().litValue.toInt
        }
        if (dut.io.data.valid.peek().litToBoolean &&
            dut.io.data.ready.peek().litToBoolean) {
          payloads += dut.io.data.bits.payload.peek().litValue
        }
        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 4000)
      assert(sendIndex == records.size)
      assert(keys == records.map(_._1))
      assert(payloads == records.map(_._2))
    }
  }
}
