/*
 * ReMoZ | quantization | Binary32MulRneSpec
 *
 * - Match IEEE binary32 edge cases and exception classes.
 * - Match randomized finite Java binary32 products exactly.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

private object Binary32MulRneOracle {
  def float(bits: Long): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)
  def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL
  def apply(lhs: Long, rhs: Long): Long = bits(float(lhs) * float(rhs))
  def isNaN(bits: Long): Boolean =
    (bits & 0x7f800000L) == 0x7f800000L &&
      (bits & 0x007fffffL) != 0L
}

class Binary32MulRneSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32MulRne"

  private def transact(
      dut: Binary32MulRne,
      lhs: Long,
      rhs: Long
  ): (Long, Int) = {
    dut.io.out.ready.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.lhsBits.poke((lhs & 0xffffffffL).U)
    dut.io.in.bits.rhsBits.poke((rhs & 0xffffffffL).U)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    var waitCycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && waitCycles < 8) {
      dut.clock.step()
      waitCycles += 1
    }
    assert(waitCycles < 8)
    dut.io.out.valid.expect(true.B)
    val result = dut.io.out.bits.storedBits.peek().litValue.longValue
    val flags = dut.io.out.bits.exceptionFlags.peek().litValue.toInt
    dut.clock.step()
    (result, flags)
  }

  private def expectOracle(
      dut: Binary32MulRne,
      lhs: Long,
      rhs: Long
  ): Unit = {
    val expected = Binary32MulRneOracle(lhs, rhs)
    val (observed, _) = transact(dut, lhs, rhs)
    if (Binary32MulRneOracle.isNaN(expected)) {
      assert(Binary32MulRneOracle.isNaN(observed))
      assert((observed & 0x00400000L) != 0L)
    } else {
      assert(observed == expected,
        f"lhs=0x$lhs%08x rhs=0x$rhs%08x " +
          f"expected=0x$expected%08x observed=0x$observed%08x")
    }
  }

  it should "match IEEE binary32 edge cases and exception classes" in {
    test(new Binary32MulRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      Seq(
        (0x3fc00000L, 0x40000000L),
        (0xbfc00000L, 0x3f000000L),
        (0x00000000L, 0xc0000000L),
        (0x80000000L, 0xc0000000L),
        (0x00000001L, 0x40000000L),
        (0x00800000L, 0x3f000000L),
        (0x7f7fffffL, 0x40000000L),
        (0x7f800000L, 0x00000000L),
        (0x7f800000L, 0xbf800000L),
        (0x7fc12345L, 0x3f800000L)
      ).foreach { case (lhs, rhs) => expectOracle(dut, lhs, rhs) }

      val (exact, exactFlags) = transact(dut, 0x3fc00000L, 0x40000000L)
      assert(exact == 0x40400000L)
      assert(exactFlags == 0)
      val (_, invalidFlags) = transact(dut, 0x7f800000L, 0x00000000L)
      assert((invalidFlags & 0x10) != 0)
      val (_, overflowFlags) = transact(dut, 0x7f7fffffL, 0x40000000L)
      assert((overflowFlags & 0x05) == 0x05)
    }
  }

  it should "match randomized finite Java binary32 products exactly" in {
    test(new Binary32MulRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0x6d756cL)
      var checked = 0
      while (checked < 5000) {
        val lhs = random.nextInt().toLong & 0xffffffffL
        val rhs = random.nextInt().toLong & 0xffffffffL
        if (((lhs >>> 23) & 0xffL) != 0xffL &&
            ((rhs >>> 23) & 0xffL) != 0xffL) {
          expectOracle(dut, lhs, rhs)
          checked += 1
        }
      }
    }
  }

  it should "preserve request order through randomized output stalls" in {
    test(new Binary32MulRne) { dut =>
      val random = new Random(0x6d756c57L)
      val requests = Vector.fill(300) {
        var lhs = random.nextInt().toLong & 0xffffffffL
        var rhs = random.nextInt().toLong & 0xffffffffL
        if (((lhs >>> 23) & 0xffL) == 0xffL) lhs = 0x3fc00000L
        if (((rhs >>> 23) & 0xffL) == 0xffL) rhs = 0x40000000L
        (lhs, rhs)
      }
      val expected = mutable.Queue.from(
        requests.map { case (lhs, rhs) => Binary32MulRneOracle(lhs, rhs) }
      )
      var sourceIndex = 0
      var cycles = 0
      var blocked: Option[(BigInt, BigInt)] = None
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      while ((sourceIndex < requests.length || expected.nonEmpty) &&
          cycles < 10000) {
        val offer = sourceIndex < requests.length
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.lhsBits.poke(requests(sourceIndex)._1.U)
          dut.io.in.bits.rhsBits.poke(requests(sourceIndex)._2.U)
        }
        val ready = random.nextInt(4) != 0
        dut.io.out.ready.poke(ready.B)
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outValid = dut.io.out.valid.peek().litToBoolean
        val observed = if (outValid) Some((
          dut.io.out.bits.storedBits.peek().litValue,
          dut.io.out.bits.exceptionFlags.peek().litValue
        )) else None
        if (outValid && !ready) {
          blocked.foreach(previous => assert(observed.contains(previous)))
          blocked = observed
        } else blocked = None
        if (outValid && ready) {
          assert(expected.nonEmpty)
          assert(observed.get._1 == expected.dequeue())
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
