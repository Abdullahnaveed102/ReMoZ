/*
 * ReMoZ | quantization | Binary32AddSubRneSpec
 *
 * - Match IEEE binary32 edge cases for addition and subtraction.
 * - Match randomized finite Java binary32 operations exactly.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

private object Binary32AddSubRneOracle {
  def float(bits: Long): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)

  def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL

  def apply(lhs: Long, rhs: Long, subtract: Boolean): Long = {
    val a = float(lhs)
    val b = float(rhs)
    bits(if (subtract) a - b else a + b)
  }

  def isNaN(bits: Long): Boolean =
    (bits & 0x7f800000L) == 0x7f800000L &&
      (bits & 0x007fffffL) != 0L
}

class Binary32AddSubRneSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32AddSubRne"

  private def transact(
      dut: Binary32AddSubRne,
      lhs: Long,
      rhs: Long,
      subtract: Boolean
  ): (Long, Int) = {
    dut.io.out.ready.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.lhsBits.poke((lhs & 0xffffffffL).U)
    dut.io.in.bits.rhsBits.poke((rhs & 0xffffffffL).U)
    dut.io.in.bits.subtract.poke(subtract.B)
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
      dut: Binary32AddSubRne,
      lhs: Long,
      rhs: Long,
      subtract: Boolean
  ): Unit = {
    val expected = Binary32AddSubRneOracle(lhs, rhs, subtract)
    val (observed, _) = transact(dut, lhs, rhs, subtract)
    if (Binary32AddSubRneOracle.isNaN(expected)) {
      assert(Binary32AddSubRneOracle.isNaN(observed),
        f"expected NaN for lhs=0x$lhs%08x rhs=0x$rhs%08x sub=$subtract")
      assert((observed & 0x00400000L) != 0L,
        f"result must be a quiet NaN, observed=0x$observed%08x")
    } else {
      assert(observed == expected,
        f"lhs=0x$lhs%08x rhs=0x$rhs%08x sub=$subtract " +
          f"expected=0x$expected%08x observed=0x$observed%08x")
    }
  }

  it should "match IEEE binary32 edge cases for addition and subtraction" in {
    test(new Binary32AddSubRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      val cases = Seq(
        (0x3f800000L, 0x40000000L, false),
        (0x3f800000L, 0x40000000L, true),
        (0x00000000L, 0x80000000L, false),
        (0x80000000L, 0x80000000L, false),
        (0x00000001L, 0x00000001L, false),
        (0x00800000L, 0x00000001L, true),
        (0x3f800000L, 0x33800000L, false),
        (0x3f800000L, 0x34400000L, false),
        (0x7f7fffffL, 0x7f7fffffL, false),
        (0x7f800000L, 0x3f800000L, false),
        (0x7f800000L, 0x7f800000L, true),
        (0x7fc12345L, 0x3f800000L, false)
      )
      cases.foreach { case (lhs, rhs, subtract) =>
        expectOracle(dut, lhs, rhs, subtract)
      }

      val (exact, exactFlags) =
        transact(dut, 0x3f800000L, 0x40000000L, subtract = false)
      assert(exact == 0x40400000L)
      assert(exactFlags == 0)

      val (_, invalidFlags) =
        transact(dut, 0x7f800000L, 0x7f800000L, subtract = true)
      assert((invalidFlags & 0x10) != 0)
      val (_, overflowFlags) =
        transact(dut, 0x7f7fffffL, 0x7f7fffffL, subtract = false)
      assert((overflowFlags & 0x05) == 0x05)
    }
  }

  it should "match randomized finite Java binary32 operations exactly" in {
    test(new Binary32AddSubRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0xadd5b32L)
      var checked = 0
      while (checked < 5000) {
        val lhs = random.nextInt().toLong & 0xffffffffL
        val rhs = random.nextInt().toLong & 0xffffffffL
        val lhsExponent = (lhs >>> 23) & 0xffL
        val rhsExponent = (rhs >>> 23) & 0xffL
        if (lhsExponent != 0xffL && rhsExponent != 0xffL) {
          expectOracle(dut, lhs, rhs, random.nextBoolean())
          checked += 1
        }
      }
    }
  }

  it should "preserve order and hold a blocked result stable" in {
    test(new Binary32AddSubRne) { dut =>
      val random = new Random(0x51a115L)
      val requests = Vector.fill(300) {
        var lhs = random.nextInt().toLong & 0xffffffffL
        var rhs = random.nextInt().toLong & 0xffffffffL
        if (((lhs >>> 23) & 0xffL) == 0xffL) lhs = 0x3f800000L
        if (((rhs >>> 23) & 0xffL) == 0xffL) rhs = 0x40000000L
        (lhs, rhs, random.nextBoolean())
      }
      val expected = mutable.Queue.from(requests.map {
        case (lhs, rhs, subtract) =>
          Binary32AddSubRneOracle(lhs, rhs, subtract)
      })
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
          val (lhs, rhs, subtract) = requests(sourceIndex)
          dut.io.in.bits.lhsBits.poke(lhs.U)
          dut.io.in.bits.rhsBits.poke(rhs.U)
          dut.io.in.bits.subtract.poke(subtract.B)
        }
        val ready = random.nextInt(4) != 0
        dut.io.out.ready.poke(ready.B)

        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outValid = dut.io.out.valid.peek().litToBoolean
        val observed = if (outValid)
          Some((
            dut.io.out.bits.storedBits.peek().litValue,
            dut.io.out.bits.exceptionFlags.peek().litValue
          ))
        else None

        if (outValid && !ready) {
          blocked.foreach(previous => assert(observed.contains(previous)))
          blocked = observed
        } else {
          blocked = None
        }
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
