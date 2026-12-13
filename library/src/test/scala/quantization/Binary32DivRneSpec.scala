/*
 * ReMoZ | quantization | Binary32DivRneSpec
 *
 * - Match IEEE binary32 edge cases and expose exception flags.
 * - Match randomized finite Java binary32 quotients exactly.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

private object Binary32DivRneOracle {
  def float(bits: Long): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)
  def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL
  def apply(numerator: Long, denominator: Long): Long =
    bits(float(numerator) / float(denominator))
  def isNaN(bits: Long): Boolean =
    (bits & 0x7f800000L) == 0x7f800000L &&
      (bits & 0x007fffffL) != 0L
}

class Binary32DivRneSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32DivRne"

  private def transact(
      dut: Binary32DivRne,
      numerator: Long,
      denominator: Long
  ): (Long, Int, Int) = {
    dut.io.out.ready.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.numeratorBits.poke((numerator & 0xffffffffL).U)
    dut.io.in.bits.denominatorBits.poke((denominator & 0xffffffffL).U)
    var admissionWait = 0
    while (!dut.io.in.ready.peek().litToBoolean && admissionWait < 100) {
      dut.clock.step()
      admissionWait += 1
    }
    assert(admissionWait < 100)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    var latency = 0
    while (!dut.io.out.valid.peek().litToBoolean && latency < 100) {
      dut.clock.step()
      latency += 1
    }
    assert(latency < 100,
      f"no quotient for numerator=0x$numerator%08x denominator=0x$denominator%08x")
    val result = dut.io.out.bits.storedBits.peek().litValue.longValue
    val flags = dut.io.out.bits.exceptionFlags.peek().litValue.toInt
    dut.clock.step()
    (result, flags, latency)
  }

  private def expectOracle(
      dut: Binary32DivRne,
      numerator: Long,
      denominator: Long
  ): Unit = {
    val expected = Binary32DivRneOracle(numerator, denominator)
    val (observed, _, _) = transact(dut, numerator, denominator)
    if (Binary32DivRneOracle.isNaN(expected)) {
      assert(Binary32DivRneOracle.isNaN(observed))
      assert((observed & 0x00400000L) != 0L)
    } else {
      assert(observed == expected,
        f"numerator=0x$numerator%08x denominator=0x$denominator%08x " +
          f"expected=0x$expected%08x observed=0x$observed%08x")
    }
  }

  it should "match IEEE binary32 edge cases and expose exception flags" in {
    test(new Binary32DivRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      Seq(
        (0x3fc00000L, 0x3f000000L),
        (0xbfc00000L, 0x3f000000L),
        (0x00000000L, 0xc0000000L),
        (0x80000000L, 0xc0000000L),
        (0x00000001L, 0x40000000L),
        (0x00800000L, 0x40000000L),
        (0x7f7fffffL, 0x00800000L),
        (0x3f800000L, 0x00000000L),
        (0x00000000L, 0x00000000L),
        (0x7f800000L, 0x7f800000L),
        (0x7fc12345L, 0x3f800000L)
      ).foreach { case (numerator, denominator) =>
        expectOracle(dut, numerator, denominator)
      }

      val (exact, exactFlags, normalLatency) =
        transact(dut, 0x3fc00000L, 0x3f000000L)
      assert(exact == 0x40400000L)
      assert(exactFlags == 0)
      assert(normalLatency >= 10)
      val (_, zeroFlags, _) =
        transact(dut, 0x3f800000L, 0x00000000L)
      assert((zeroFlags & 0x08) != 0)
      val (_, invalidFlags, _) =
        transact(dut, 0x00000000L, 0x00000000L)
      assert((invalidFlags & 0x10) != 0)
    }
  }

  it should "match randomized finite Java binary32 quotients exactly" in {
    test(new Binary32DivRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0xd171deL)
      var checked = 0
      while (checked < 1000) {
        val numerator = random.nextInt().toLong & 0xffffffffL
        val denominator = random.nextInt().toLong & 0xffffffffL
        val finite =
          ((numerator >>> 23) & 0xffL) != 0xffL &&
          ((denominator >>> 23) & 0xffL) != 0xffL
        val denominatorNonzero = (denominator & 0x7fffffffL) != 0L
        if (finite && denominatorNonzero) {
          expectOracle(dut, numerator, denominator)
          checked += 1
        }
      }
    }
  }

  it should "retain a completed quotient and recover admission after stalls" in {
    test(new Binary32DivRne) { dut =>
      val requests = Vector(
        (0x3f800000L, 0x40400000L),
        (0xc1200000L, 0x40000000L),
        (0x00800000L, 0x3f000000L),
        (0x7f7fffffL, 0x40000000L)
      )
      val expected = mutable.Queue.from(
        requests.map { case (a, b) => Binary32DivRneOracle(a, b) }
      )
      var sourceIndex = 0
      var cycles = 0
      var blocked: Option[(BigInt, BigInt)] = None
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      while ((sourceIndex < requests.length || expected.nonEmpty) &&
          cycles < 1000) {
        val offer = sourceIndex < requests.length
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.numeratorBits.poke(requests(sourceIndex)._1.U)
          dut.io.in.bits.denominatorBits.poke(requests(sourceIndex)._2.U)
        }
        val ready = cycles % 7 >= 3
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
