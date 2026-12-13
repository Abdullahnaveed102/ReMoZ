/*
 * ReMoZ | infrastructure | SynchronousByteStoreSpec
 *
 * - Preserve tagged read order while prefetching across stalls.
 * - Enforce write priority and drain accepted reads before writing.
 */

package modularhwcomp.infrastructure

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Continuous-read, tag-order, and backpressure checks for byte storage. */
class SynchronousByteStoreSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SynchronousByteStore"

  it should "preserve tagged read order while prefetching across stalls" in {
    test(new SynchronousByteStore(32, 5, 3)) { dut =>
      val values = (0 until 16).map(index =>
        ((index * 37) ^ 0xa5) & 0xff
      )
      val addresses = Seq(7, 1, 15, 0, 9, 3, 14, 2, 11, 5)
      val random = new Random(0x53594e43)

      dut.io.write.valid.poke(false.B)
      dut.io.read.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      for ((value, address) <- values.zipWithIndex) {
        dut.io.write.bits.address.poke(address.U)
        dut.io.write.bits.data.poke(value.U)
        dut.io.write.valid.poke(true.B)
        while (!dut.io.write.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
      }
      dut.io.write.valid.poke(false.B)

      var requested = 0
      val observed = ArrayBuffer.empty[(Int, Int)]
      var cycles = 0
      while (observed.size < addresses.size && cycles < 300) {
        val offerRead = requested < addresses.size
        dut.io.read.valid.poke(offerRead.B)
        if (offerRead) {
          dut.io.read.bits.address.poke(addresses(requested).U)
          dut.io.read.bits.tag.poke(requested.U)
        }
        val ready = random.nextInt(4) != 0
        dut.io.out.ready.poke(ready.B)

        val readFire =
          offerRead && dut.io.read.ready.peek().litToBoolean
        val outFire =
          ready && dut.io.out.valid.peek().litToBoolean
        if (outFire) {
          observed += ((
            dut.io.out.bits.tag.peek().litValue.toInt,
            dut.io.out.bits.data.peek().litValue.toInt
          ))
        }

        dut.clock.step()
        if (readFire) requested += 1
        cycles += 1
      }

      assert(cycles < 300)
      assert(requested == addresses.size)
      assert(observed.map(_._1).toSeq == addresses.indices)
      assert(observed.map(_._2).toSeq == addresses.map(values))
    }
  }

  it should "enforce write priority and drain accepted reads before writing" in {
    test(new SynchronousByteStore(17, 3, 3)) { dut =>
      dut.io.write.valid.poke(false.B)
      dut.io.read.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      // Initialize one location.
      dut.io.write.bits.address.poke(3.U)
      dut.io.write.bits.data.poke(0x5a.U)
      dut.io.write.valid.poke(true.B)
      dut.io.write.ready.expect(true.B)
      dut.clock.step()

      // When both transactions are offered while idle, the write wins.
      dut.io.write.bits.address.poke(4.U)
      dut.io.write.bits.data.poke(0xa4.U)
      dut.io.read.bits.address.poke(3.U)
      dut.io.read.bits.tag.poke(5.U)
      dut.io.read.valid.poke(true.B)
      dut.io.write.ready.expect(true.B)
      dut.io.read.ready.expect(false.B)
      dut.clock.step()

      // Accept the delayed read, then prove a writer cannot overtake it.
      dut.io.write.valid.poke(false.B)
      dut.io.read.ready.expect(true.B)
      dut.clock.step()
      dut.io.read.valid.poke(false.B)
      dut.io.write.valid.poke(true.B)
      dut.io.write.bits.address.poke(5.U)
      dut.io.write.bits.data.poke(0xc5.U)
      dut.io.write.ready.expect(false.B)

      var waitCycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && waitCycles < 8) {
        dut.io.write.ready.expect(false.B)
        dut.clock.step()
        waitCycles += 1
      }
      assert(waitCycles < 8)
      dut.io.out.bits.tag.expect(5.U)
      dut.io.out.bits.data.expect(0x5a.U)

      // The queued response must remain stable until accepted.
      dut.clock.step(2)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.tag.expect(5.U)
      dut.io.out.bits.data.expect(0x5a.U)
      dut.io.write.ready.expect(false.B)

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.write.ready.expect(true.B)
      dut.clock.step()
      dut.io.write.valid.poke(false.B)
    }
  }

  it should "reserve exactly the configured number of stalled responses" in {
    test(new SynchronousByteStore(17, 2, 3)) { dut =>
      dut.io.write.valid.poke(false.B)
      dut.io.read.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      for (address <- 0 until 4) {
        dut.io.write.bits.address.poke(address.U)
        dut.io.write.bits.data.poke((0x40 + address).U)
        dut.io.write.valid.poke(true.B)
        dut.io.write.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.write.valid.poke(false.B)

      var accepted = 0
      dut.io.read.valid.poke(true.B)
      for (_ <- 0 until 6) {
        dut.io.read.bits.address.poke(accepted.min(3).U)
        dut.io.read.bits.tag.poke((accepted & 3).U)
        if (dut.io.read.ready.peek().litToBoolean) accepted += 1
        dut.clock.step()
      }
      assert(accepted == 3)
      dut.io.read.ready.expect(false.B)
      dut.io.read.valid.poke(false.B)

      val observed = ArrayBuffer.empty[(Int, Int)]
      dut.io.out.ready.poke(true.B)
      var cycles = 0
      while (observed.size < 3 && cycles < 12) {
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += ((
            dut.io.out.bits.tag.peek().litValue.toInt,
            dut.io.out.bits.data.peek().litValue.toInt
          ))
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.toSeq == Seq((0, 0x40), (1, 0x41), (2, 0x42)))
    }
  }
}
