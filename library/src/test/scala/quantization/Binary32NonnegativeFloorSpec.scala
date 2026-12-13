/*
 * ReMoZ | quantization | Binary32NonnegativeFloorSpec
 *
 * - Accept both zeros, positive subnormals, and exact integers.
 * - Floor positive fractions toward zero.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class Binary32NonnegativeFloorSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Binary32NonnegativeFloor"

  private def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL

  private def transact(dut: Binary32NonnegativeFloor, raw: Long):
      (BigInt, Boolean, Boolean) = {
    dut.io.out.ready.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.valueBits.poke((raw & 0xffffffffL).U)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    dut.io.out.valid.expect(true.B)
    val result = (
      dut.io.out.bits.value.peek().litValue,
      dut.io.out.bits.isValid.peek().litToBoolean,
      dut.io.out.bits.inexact.peek().litToBoolean
    )
    dut.clock.step()
    result
  }

  it should "accept both zeros, positive subnormals, and exact integers" in {
    test(new Binary32NonnegativeFloor(17)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      assert(transact(dut, 0x00000000L) == (BigInt(0), true, false))
      assert(transact(dut, 0x80000000L) == (BigInt(0), true, false))
      assert(transact(dut, 0x00000001L) == (BigInt(0), true, true))
      assert(transact(dut, bits(1.0f)) == (BigInt(1), true, false))
      assert(transact(dut, bits(65535.0f)) == (BigInt(65535), true, false))
      assert(transact(dut, bits(131071.0f)) ==
        (BigInt(131071), true, false))
    }
  }

  it should "floor positive fractions toward zero" in {
    test(new Binary32NonnegativeFloor(17)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      Seq(0.25f, 0.99999994f, 1.25f, 17.75f, 65534.75f).foreach { value =>
        val observed = transact(dut, bits(value))
        assert(observed == (BigInt(value.toLong), true, true), value.toString)
      }
    }
  }

  it should "reject negative nonzero, non-finite, and overflowing inputs" in {
    test(new Binary32NonnegativeFloor(17)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      Seq(
        bits(-java.lang.Float.MIN_VALUE), bits(-0.25f), bits(-1.0f),
        0x7f800000L, 0xff800000L, 0x7fc12345L,
        bits(131072.0f), bits(java.lang.Float.MAX_VALUE)
      ).foreach { raw =>
        assert(transact(dut, raw) == (BigInt(0), false, false),
          f"raw=0x$raw%08x")
      }
    }
  }

  it should "match randomized positive finite in-range binary32 values" in {
    test(new Binary32NonnegativeFloor(17)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0x666c6f6f72L)
      var checked = 0
      while (checked < 5000) {
        val raw = random.nextInt() & 0x7fffffff
        val value = java.lang.Float.intBitsToFloat(raw)
        if (java.lang.Float.isFinite(value) && value < 131072.0f) {
          val expected = value.toLong
          val observed = transact(dut, raw.toLong)
          assert(observed._1 == BigInt(expected), f"raw=0x$raw%08x")
          assert(observed._2, f"raw=0x$raw%08x")
          assert(observed._3 == (value != expected.toFloat), f"raw=0x$raw%08x")
          checked += 1
        }
      }
    }
  }

  it should "preserve order and freeze a blocked result" in {
    test(new Binary32NonnegativeFloor(17)) { dut =>
      val random = new Random(0x666c6f7751L)
      val requests = Vector.fill(300) {
        val value = random.nextInt(131072).toFloat +
          (if (random.nextBoolean()) 0.5f else 0.0f)
        bits(value)
      }
      val expected = mutable.Queue.from(requests.map { raw =>
        val value = java.lang.Float.intBitsToFloat(raw.toInt)
        (BigInt(value.toLong), value != value.toLong.toFloat)
      })
      var sourceIndex = 0
      var cycles = 0
      var blocked: Option[(BigInt, Boolean, Boolean)] = None
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      while ((sourceIndex < requests.length || expected.nonEmpty) &&
          cycles < 10000) {
        val offer = sourceIndex < requests.length
        dut.io.in.valid.poke(offer.B)
        if (offer) dut.io.in.bits.valueBits.poke(requests(sourceIndex).U)
        val ready = random.nextInt(4) != 0
        dut.io.out.ready.poke(ready.B)
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outValid = dut.io.out.valid.peek().litToBoolean
        val observed = if (outValid) Some((
          dut.io.out.bits.value.peek().litValue,
          dut.io.out.bits.isValid.peek().litToBoolean,
          dut.io.out.bits.inexact.peek().litToBoolean
        )) else None
        if (outValid && !ready) {
          blocked.foreach(previous => assert(observed.contains(previous)))
          blocked = observed
        } else blocked = None
        if (outValid && ready) {
          val next = expected.dequeue()
          assert(observed.contains((next._1, true, next._2)))
        }
        dut.clock.step()
        if (inFire) sourceIndex += 1
        cycles += 1
      }
      assert(sourceIndex == requests.length)
      assert(expected.isEmpty)
    }
  }
}
