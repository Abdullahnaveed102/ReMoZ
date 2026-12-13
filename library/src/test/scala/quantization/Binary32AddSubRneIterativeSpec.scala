/*
 * ReMoZ | quantization | Binary32AddSubRneIterativeSpec
 *
 * - Match the selected HardFloat service and Java finite arithmetic.
 * - Hold a completed result and enforce one-request ownership.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

/** Independent equivalence and reservation tests for the timing-oriented adder. */
class Binary32AddSubRneIterativeSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32AddSubRneIterative"

  private final case class Request(lhs: Long, rhs: Long, subtract: Boolean)
  private final case class Response(bits: Long, flags: Int)

  private def finite(bits: Long): Boolean =
    ((bits >>> 23) & 0xffL) != 0xffL

  private def javaBits(request: Request): Long = {
    val lhs = java.lang.Float.intBitsToFloat(request.lhs.toInt)
    val rhs = java.lang.Float.intBitsToFloat(request.rhs.toInt)
    java.lang.Float.floatToRawIntBits(
      if (request.subtract) lhs - rhs else lhs + rhs
    ).toLong & 0xffffffffL
  }

  private def transactReference(
      dut: Binary32AddSubRne,
      request: Request
  ): Response = {
    dut.io.out.ready.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.lhsBits.poke(request.lhs.U)
    dut.io.in.bits.rhsBits.poke(request.rhs.U)
    dut.io.in.bits.subtract.poke(request.subtract.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 16) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 16)
    val response = Response(
      dut.io.out.bits.storedBits.peek().litValue.longValue,
      dut.io.out.bits.exceptionFlags.peek().litValue.toInt
    )
    dut.clock.step()
    response
  }

  private def transactCandidate(
      dut: Binary32AddSubRneIterative,
      request: Request
  ): Response = {
    dut.io.out.ready.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.lhsBits.poke(request.lhs.U)
    dut.io.in.bits.rhsBits.poke(request.rhs.U)
    dut.io.in.bits.subtract.poke(request.subtract.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 16) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 16)
    val response = Response(
      dut.io.out.bits.storedBits.peek().litValue.longValue,
      dut.io.out.bits.exceptionFlags.peek().litValue.toInt
    )
    dut.clock.step()
    response
  }

  it should "match the selected HardFloat service and Java finite arithmetic" in {
    val directed = Vector(
      Request(0x3f800000L, 0x40000000L, false),
      Request(0x3f800000L, 0x40000000L, true),
      Request(0x00000000L, 0x80000000L, false),
      Request(0x80000000L, 0x80000000L, false),
      Request(0x00000000L, 0x00000000L, true),
      Request(0x80000000L, 0x00000000L, true),
      Request(0x00000001L, 0x00000001L, false),
      Request(0x00800000L, 0x007fffffL, true),
      Request(0x3f800000L, 0x33800000L, false),
      Request(0x3f800000L, 0x34400000L, false),
      Request(0x7f7fffffL, 0x7f7fffffL, false),
      Request(0x7f800000L, 0x3f800000L, false),
      Request(0x7f800000L, 0x7f800000L, true),
      Request(0xff800000L, 0x7f800000L, false),
      Request(0x7fc12345L, 0x3f800000L, false),
      Request(0x7f812345L, 0x3f800000L, false)
    )
    val random = new Random(0x17e2a55L)
    val randomized = Vector.fill(20000) {
      Request(
        random.nextInt().toLong & 0xffffffffL,
        random.nextInt().toLong & 0xffffffffL,
        random.nextBoolean()
      )
    }
    val requests = directed ++ randomized
    val expected = mutable.ArrayBuffer.empty[Response]

    test(new Binary32AddSubRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      requests.foreach(request =>
        expected += transactReference(dut, request))
    }

    test(new Binary32AddSubRneIterative) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      requests.zip(expected).foreach { case (request, reference) =>
        val observed = transactCandidate(dut, request)
        assert(observed == reference,
          f"lhs=0x${request.lhs}%08x rhs=0x${request.rhs}%08x " +
            s"subtract=${request.subtract} expected=${reference} observed=${observed}")
        if (finite(request.lhs) && finite(request.rhs)) {
          val independent = javaBits(request)
          val independentIsNaN =
            (independent & 0x7f800000L) == 0x7f800000L &&
              (independent & 0x007fffffL) != 0L
          if (!independentIsNaN)
            assert(observed.bits == independent,
              f"Java mismatch lhs=0x${request.lhs}%08x " +
                f"rhs=0x${request.rhs}%08x")
        }
      }
    }
  }

  it should "hold a completed result and enforce one-request ownership" in {
    test(new Binary32AddSubRneIterative) { dut =>
      val request = Request(0x3f800000L, 0x33800000L, false)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.lhsBits.poke(request.lhs.U)
      dut.io.in.bits.rhsBits.poke(request.rhs.U)
      dut.io.in.bits.subtract.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 16) {
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 16)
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
