/*
 * ReMoZ | adapters | BytePackerSpec
 *
 * - Pack full and partial frames while preserving byte order.
 * - Accept the next group while a completed beat retires.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.pokeByteBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Covers full beats, partial final beats, consecutive frames, and output stalls. */
class BytePackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BytePacker"

  it should "pack full and partial frames while preserving byte order" in {
    test(new BytePacker(outBytes = 4)) { dut =>
      val inputs = Seq(
        (1, true, false), (2, false, false), (3, false, false), (4, false, false),
        (5, false, false), (6, false, false), (7, false, true),
        (0xaa, true, false), (0xbb, false, false), (0xcc, false, false), (0xdd, false, true)
      )
      val expected = Seq(
        (BigInt("04030201", 16), 4, true, false),
        (BigInt("00070605", 16), 3, false, true),
        (BigInt("ddccbbaa", 16), 4, true, true)
      )
      val observed = ArrayBuffer.empty[(BigInt, Int, Boolean, Boolean)]
      val random = new Random(0xb17e)
      var sendIndex = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      var cycles = 0
      while (observed.size < expected.size && cycles < 500) {
        if (sendIndex < inputs.size) {
          val (byte, start, end) = inputs(sendIndex)
          pokeByteBeat(dut.io.in.bits, byte, nBytes = 1, start, end)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean

        if (outFire) {
          observed += ((
            dut.io.out.bits.data.peek().litValue,
            dut.io.out.bits.nBytes.peek().litValue.toInt,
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

  it should "accept the next group while a completed beat retires" in {
    test(new BytePacker(outBytes = 4)) { dut =>
      val inputs = (1 to 8).map { value =>
        (value, value == 1, value == 8)
      }
      val observed = ArrayBuffer.empty[BigInt]
      var sent = 0
      var sawRetireRefill = false
      var cycles = 0

      dut.io.out.ready.poke(true.B)
      while (observed.size < 2 && cycles < 32) {
        val offer = sent < inputs.size
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          val (byte, start, end) = inputs(sent)
          pokeByteBeat(dut.io.in.bits, byte, nBytes = 1, start, end)
        }

        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        if (inFire && outFire) sawRetireRefill = true
        if (outFire) observed += dut.io.out.bits.data.peek().litValue

        dut.clock.step()
        if (inFire) sent += 1
        cycles += 1
      }

      assert(sent == inputs.size)
      assert(observed.toSeq == Seq(
        BigInt("04030201", 16),
        BigInt("08070605", 16)))
      assert(sawRetireRefill,
        "BytePacker inserted a bubble instead of accepting on output retirement")
    }
  }
}
