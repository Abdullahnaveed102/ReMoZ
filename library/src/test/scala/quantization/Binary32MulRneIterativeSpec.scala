/*
 * ReMoZ | quantization | Binary32MulRneIterativeSpec
 *
 * - Match the selected HardFloat service and Java finite arithmetic.
 * - Distinguish exact, inexact and tiny products that round to the same normal word.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

/** Equivalence and ownership checks for the timing-oriented multiplier. */
class Binary32MulRneIterativeSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32MulRneIterative"

  private final case class Request(lhs: Long, rhs: Long)
  private final case class Response(bits: Long, flags: Int)

  private def finite(bits: Long): Boolean =
    ((bits >>> 23) & 0xffL) != 0xffL

  private def javaBits(request: Request): Long = {
    val lhs = java.lang.Float.intBitsToFloat(request.lhs.toInt)
    val rhs = java.lang.Float.intBitsToFloat(request.rhs.toInt)
    java.lang.Float.floatToRawIntBits(lhs * rhs).toLong & 0xffffffffL
  }

  private def transactReference(
      dut: Binary32MulRne,
      request: Request
  ): Response = {
    dut.io.out.ready.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.lhsBits.poke(request.lhs.U)
    dut.io.in.bits.rhsBits.poke(request.rhs.U)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 40) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 40)
    val response = Response(
      dut.io.out.bits.storedBits.peek().litValue.longValue,
      dut.io.out.bits.exceptionFlags.peek().litValue.toInt
    )
    dut.clock.step()
    response
  }

  private def transactCandidate(
      dut: Binary32MulRneIterative,
      request: Request
  ): Response = {
    dut.io.out.ready.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.lhsBits.poke(request.lhs.U)
    dut.io.in.bits.rhsBits.poke(request.rhs.U)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 40) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 40)
    val response = Response(
      dut.io.out.bits.storedBits.peek().litValue.longValue,
      dut.io.out.bits.exceptionFlags.peek().litValue.toInt
    )
    dut.clock.step()
    response
  }

  it should "match the selected HardFloat service and Java finite arithmetic" in {
    val directed = Vector(
      Request(0x3fc00000L, 0x40000000L),
      Request(0xbfc00000L, 0x3f000000L),
      Request(0x00000000L, 0xc0000000L),
      Request(0x80000000L, 0xc0000000L),
      Request(0x00000001L, 0x40000000L),
      Request(0x00800000L, 0x3f000000L),
      Request(0x007fffffL, 0x3f800001L),
      Request(0x7f7fffffL, 0x40000000L),
      Request(0x7f800000L, 0x00000000L),
      Request(0x7f800000L, 0xbf800000L),
      Request(0xff800000L, 0xbf800000L),
      Request(0x7fc12345L, 0x3f800000L),
      Request(0x7f812345L, 0x3f800000L)
    )
    val random = new Random(0x17e2d55L)
    val randomized = Vector.fill(20000) {
      Request(
        random.nextInt().toLong & 0xffffffffL,
        random.nextInt().toLong & 0xffffffffL
      )
    }
    val requests = directed ++ randomized
    val expected = mutable.ArrayBuffer.empty[Response]

    test(new Binary32MulRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      requests.foreach(request =>
        expected += transactReference(dut, request))
    }

    test(new Binary32MulRneIterative) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      requests.zip(expected).foreach { case (request, reference) =>
        val observed = transactCandidate(dut, request)
        assert(observed == reference,
          f"lhs=0x${request.lhs}%08x rhs=0x${request.rhs}%08x " +
            s"expected=${reference} observed=${observed}")
        if (finite(request.lhs) && finite(request.rhs)) {
          val independent = javaBits(request)
          assert(observed.bits == independent,
            f"Java mismatch lhs=0x${request.lhs}%08x " +
              f"rhs=0x${request.rhs}%08x")
        }
      }
    }
  }

  it should "distinguish exact, inexact and tiny products that round to the same normal word" in {
    val cases = Seq(
      (0x00400000L, 0x40000000L, 0), // exact smallest normal
      (0x007fffffL, 0x3f800001L, 1), // inexact, not tiny after precision rounding
      (0x00800000L, 0x3f7fffffL, 3), // halfway below min normal, tiny and inexact
      (0x00ffffffL, 0x3f000000L, 3))
    for (fast <- Seq(false, true)) {
      test(new Binary32MulRneIterative(fast)) { dut =>
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        for ((a,b,f) <- cases; sa <- Seq(0L, 0x80000000L);
             sb <- Seq(0L, 0x80000000L); reverse <- Seq(false,true)) {
          val x = a | sa; val y = b | sb
          val request = if (reverse) Request(y,x) else Request(x,y)
          assert(transactCandidate(dut,request) == Response(0x00800000L | (sa ^ sb), f))
        }
      }
    }
  }

  it should "hold a completed product and enforce one-request ownership" in {
    test(new Binary32MulRneIterative) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.lhsBits.poke("h3fc00000".U)
      dut.io.in.bits.rhsBits.poke("h40000000".U)
      dut.io.out.ready.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 40) {
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 40)
      dut.io.out.bits.storedBits.expect("h40400000".U)
      val held = (
        dut.io.out.bits.storedBits.peek().litValue,
        dut.io.out.bits.exceptionFlags.peek().litValue
      )
      for (_ <- 0 until 8) {
        dut.io.out.valid.expect(true.B)
        dut.io.in.ready.expect(false.B)
        assert(dut.io.out.bits.storedBits.peek().litValue == held._1)
        assert(dut.io.out.bits.exceptionFlags.peek().litValue == held._2)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
    }
  }
}
