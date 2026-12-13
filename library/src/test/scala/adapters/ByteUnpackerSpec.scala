/*
 * ReMoZ | adapters | ByteUnpackerSpec
 *
 * - Unpack valid low lanes and place frame markers on scalar bytes.
 * - Load the next wide beat while the final scalar byte retires.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.pokeByteBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks low-lane byte order and exact placement of scalar frame markers. */
class ByteUnpackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ByteUnpacker"

  it should "unpack valid low lanes and place frame markers on scalar bytes" in {
    test(new ByteUnpacker(inBytes = 4)) { dut =>
      val inputs = Seq(
        (BigInt("04030201", 16), 4, true, false),
        (BigInt("00070605", 16), 3, false, true),
        (BigInt("ddccbbaa", 16), 4, true, true)
      )
      val expected = Seq(
        (1, true, false), (2, false, false), (3, false, false), (4, false, false),
        (5, false, false), (6, false, false), (7, false, true),
        (0xaa, true, false), (0xbb, false, false), (0xcc, false, false), (0xdd, false, true)
      )
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val random = new Random(0x0bad)
      var sendIndex = 0
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < expected.size && cycles < 500) {
        if (sendIndex < inputs.size) {
          val (data, count, start, end) = inputs(sendIndex)
          pokeByteBeat(dut.io.in.bits, data, count, start, end)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean

        if (outFire) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }

        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }

      assert(sendIndex == inputs.size)
      assert(observed.toSeq == expected)
    }
  }

  it should "load the next wide beat while the final scalar byte retires" in {
    test(new ByteUnpacker(inBytes = 4)) { dut =>
      val inputs = Seq(
        (BigInt("04030201", 16), true, false),
        (BigInt("08070605", 16), false, true)
      )
      val observed = ArrayBuffer.empty[Int]
      var sent = 0
      var sawRetireRefill = false
      var cycles = 0

      dut.io.out.ready.poke(true.B)
      while (observed.size < 8 && cycles < 32) {
        val offer = sent < inputs.size
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          val (data, start, end) = inputs(sent)
          pokeByteBeat(dut.io.in.bits, data, nBytes = 4, start, end)
        }

        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        if (inFire && outFire) sawRetireRefill = true
        if (outFire)
          observed += dut.io.out.bits.data.peek().litValue.toInt

        dut.clock.step()
        if (inFire) sent += 1
        cycles += 1
      }

      assert(sent == inputs.size)
      assert(observed.toSeq == (1 to 8))
      assert(sawRetireRefill,
        "ByteUnpacker inserted a bubble instead of accepting on final-byte retirement")
    }
  }
  it should "preserve framing and retire-refill behavior at widths two and eight" in {
    Seq(2, 8).foreach { inBytes =>
      test(new ByteUnpacker(inBytes = inBytes)) { dut =>
        val first = (1 to inBytes).toVector
        val second = ((inBytes + 1) until (2 * inBytes)).toVector
        val inputs = Seq((first, true, false), (second, false, true))
        val expected = first ++ second
        val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
        val random = new Random(0x8b17 + inBytes)
        var sent = 0
        var cycles = 0
        var sawRetireRefill = false

        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        while (observed.size < expected.size && cycles < 1000) {
          val offer = sent < inputs.size
          dut.io.in.valid.poke(offer.B)
          if (offer) {
            val (bytes, start, end) = inputs(sent)
            val data = bytes.zipWithIndex.foldLeft(BigInt(0)) {
              case (value, (byte, lane)) =>
                value | (BigInt(byte) << (8 * lane))
            }
            pokeByteBeat(dut.io.in.bits, data, bytes.size, start, end)
          }
          dut.io.out.ready.poke((cycles % 5 != 1 && random.nextBoolean()).B)

          val inFire = offer && dut.io.in.ready.peek().litToBoolean
          val outFire = dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
          if (inFire && outFire && sent == 1) sawRetireRefill = true
          if (outFire) {
            observed += ((
              dut.io.out.bits.data.peek().litValue.toInt,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean
            ))
          }

          dut.clock.step()
          if (inFire) sent += 1
          cycles += 1
        }

        assert(sent == inputs.size && observed.size == expected.size)
        assert(observed.map(_._1).toVector == expected)
        assert(observed.head._2 && !observed.head._3)
        assert(observed.tail.forall(!_._2))
        assert(observed.init.forall(!_._3) && observed.last._3)
        assert(sawRetireRefill,
          s"ByteUnpacker($inBytes) did not refill on final-lane retirement")
      }
    }
  }
}
