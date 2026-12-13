/*
 * ReMoZ | quantization | IterativeUnsignedDividerSpec
 *
 * - Match unsigned software division across edge and random requests.
 * - Reject division by zero without exposing data and recover.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies exact division, fixed iteration count, stalls, and zero recovery. */
class IterativeUnsignedDividerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "IterativeUnsignedDivider"

  it should "match unsigned software division across edge and random requests" in {
    test(new IterativeUnsignedDivider(32)) { dut =>
      val random = new Random(0xD1A1DE)
      val mask = (BigInt(1) << 32) - 1
      val requests =
        Seq(
          BigInt(0) -> BigInt(1),
          BigInt(1) -> BigInt(1),
          mask -> BigInt(1),
          mask -> mask,
          mask -> BigInt("80000000", 16),
          BigInt("80000000", 16) -> BigInt(3)
        ) ++ Seq.fill(80) {
          val dividend = BigInt(32, random)
          var divisor = BigInt(32, random)
          if (divisor == 0) divisor = 1
          dividend -> divisor
        }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      requests.foreach { case (dividend, divisor) =>
        dut.io.in.bits.dividend.poke(dividend.U)
        dut.io.in.bits.divisor.poke(divisor.U)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        // One restoring bit is consumed per cycle. No early data-dependent
        // completion is allowed because it would change the timing contract.
        for (_ <- 0 until 31) {
          dut.io.out.valid.expect(false.B)
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.out.valid.expect(true.B)

        val expectedQuotient = dividend / divisor
        val expectedRemainder = dividend % divisor
        var retired = false
        var stalledSnapshot: Option[(BigInt, BigInt)] = None
        var cycles = 0
        while (!retired && cycles < 100) {
          val quotient = dut.io.out.bits.quotient.peek().litValue
          val remainder = dut.io.out.bits.remainder.peek().litValue
          assert(quotient == expectedQuotient)
          assert(remainder == expectedRemainder)
          stalledSnapshot.foreach(previous =>
            assert(previous == (quotient, remainder))
          )

          val ready = random.nextBoolean()
          dut.io.out.ready.poke(ready.B)
          if (!ready) stalledSnapshot = Some(quotient -> remainder)
          dut.clock.step()
          retired = ready
          cycles += 1
        }
        assert(retired)
        dut.io.out.ready.poke(false.B)
      }
    }
  }

  it should "reject division by zero without exposing data and recover" in {
    test(new IterativeUnsignedDivider(16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.dividend.poke(12345.U)
      dut.io.in.bits.divisor.poke(0.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      dut.io.in.bits.dividend.poke(12345.U)
      dut.io.in.bits.divisor.poke(37.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 20) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20)
      dut.io.out.bits.quotient.expect((12345 / 37).U)
      dut.io.out.bits.remainder.expect((12345 % 37).U)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "exhaustively divide every legal nonzero width-2 and width-3 operand" in {
    Seq(2, 3).foreach { width =>
      test(new IterativeUnsignedDivider(width)) { dut =>
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()

        val limit = 1 << width
        for {
          dividend <- 0 until limit
          divisor <- 1 until limit
        } {
          dut.io.in.bits.dividend.poke(dividend.U)
          dut.io.in.bits.divisor.poke(divisor.U)
          dut.io.in.valid.poke(true.B)
          dut.io.in.ready.expect(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)

          for (_ <- 0 until width) {
            dut.io.in.ready.expect(false.B)
            dut.io.out.valid.expect(false.B)
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
          }
          dut.io.out.valid.expect(true.B)
          dut.io.in.ready.expect(false.B)
          dut.io.out.bits.quotient.expect((dividend / divisor).U)
          dut.io.out.bits.remainder.expect((dividend % divisor).U)
          dut.clock.step()
          dut.io.out.valid.expect(false.B)
          dut.io.in.ready.expect(true.B)
        }
      }
    }
  }

  it should "divide representative full-range width-64 operands" in {
    test(new IterativeUnsignedDivider(64)) { dut =>
      val max = (BigInt(1) << 64) - 1
      val high = BigInt(1) << 63
      val requests = Seq(
        BigInt(0) -> BigInt(1),
        BigInt(1) -> max,
        max -> BigInt(1),
        max -> max,
        max -> high,
        high -> BigInt(3),
        max -> BigInt("100000001", 16)
      )
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      requests.foreach { case (dividend, divisor) =>
        dut.io.in.bits.dividend.poke(dividend.U)
        dut.io.in.bits.divisor.poke(divisor.U)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        for (_ <- 0 until 64) {
          dut.io.in.ready.expect(false.B)
          dut.io.out.valid.expect(false.B)
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }
        dut.io.out.valid.expect(true.B)
        dut.io.in.ready.expect(false.B)
        dut.io.out.bits.quotient.expect((dividend / divisor).U)
        dut.io.out.bits.remainder.expect((dividend % divisor).U)
        dut.clock.step()
        dut.io.out.valid.expect(false.B)
        dut.io.in.ready.expect(true.B)
      }
    }
  }

  it should "measure a no-stall initiation interval of width plus two cycles" in {
    val width = 8
    test(new IterativeUnsignedDivider(width)) { dut =>
      val requests = Vector(231 -> 7, 255 -> 16, 173 -> 29, 64 -> 255)
      val acceptedAt = ArrayBuffer.empty[Int]
      var sent = 0
      var received = 0
      var outstanding = false
      var cycle = 0

      dut.io.out.ready.poke(true.B)
      while (received < requests.length) {
        if (sent < requests.length) {
          val (dividend, divisor) = requests(sent)
          dut.io.in.bits.dividend.poke(dividend.U)
          dut.io.in.bits.divisor.poke(divisor.U)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        if (outstanding) dut.io.in.ready.expect(false.B)
        val inputFire =
          dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outputFire = dut.io.out.valid.peek().litToBoolean
        if (outputFire) {
          val (dividend, divisor) = requests(received)
          dut.io.out.bits.quotient.expect((dividend / divisor).U)
          dut.io.out.bits.remainder.expect((dividend % divisor).U)
          dut.io.in.ready.expect(false.B)
        }

        dut.clock.step()
        if (inputFire) {
          acceptedAt += cycle
          sent += 1
          outstanding = true
        }
        if (outputFire) {
          received += 1
          outstanding = false
        }
        cycle += 1
        assert(cycle < 100)
      }

      assert(acceptedAt.size == requests.size)
      assert(acceptedAt.zip(acceptedAt.drop(1)).forall { case (previous, next) =>
        next - previous == width + 2
      })
    }
  }

  it should "hold a completed result under backpressure and block input refill" in {
    val width = 8
    test(new IterativeUnsignedDivider(width)) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.dividend.poke(200.U)
      dut.io.in.bits.divisor.poke(13.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      for (_ <- 0 until width) {
        dut.io.out.valid.expect(false.B)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.quotient.expect((200 / 13).U)
      dut.io.out.bits.remainder.expect((200 % 13).U)

      dut.io.in.bits.dividend.poke(99.U)
      dut.io.in.bits.divisor.poke(8.U)
      dut.io.in.valid.poke(true.B)
      for (_ <- 0 until 3) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.quotient.expect((200 / 13).U)
        dut.io.out.bits.remainder.expect((200 % 13).U)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }

      dut.io.out.ready.poke(true.B)
      dut.io.out.valid.expect(true.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      for (_ <- 0 until width) {
        dut.io.out.valid.expect(false.B)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.quotient.expect((99 / 8).U)
      dut.io.out.bits.remainder.expect((99 % 8).U)
    }
  }

  it should "accept consecutive zero requests and recover during the error pulse" in {
    val width = 8
    test(new IterativeUnsignedDivider(width)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)

      dut.io.in.bits.dividend.poke(111.U)
      dut.io.in.bits.divisor.poke(0.U)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()

      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.in.bits.dividend.poke(222.U)
      dut.io.in.bits.divisor.poke(0.U)
      dut.clock.step()

      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.in.bits.dividend.poke(217.U)
      dut.io.in.bits.divisor.poke(9.U)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.error.valid.expect(false.B)
      dut.io.in.ready.expect(false.B)
      for (_ <- 0 until width) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.quotient.expect((217 / 9).U)
      dut.io.out.bits.remainder.expect((217 % 9).U)
    }
  }

  it should "clear busy and stalled-result state on reset and remain reusable" in {
    val width = 8
    test(new IterativeUnsignedDivider(width)) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.dividend.poke(199.U)
      dut.io.in.bits.divisor.poke(11.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step(3)
      dut.io.in.ready.expect(false.B)

      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)

      dut.io.in.bits.dividend.poke(144.U)
      dut.io.in.bits.divisor.poke(12.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      for (_ <- 0 until width) dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.quotient.expect(12.U)
      dut.io.out.bits.remainder.expect(0.U)

      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
