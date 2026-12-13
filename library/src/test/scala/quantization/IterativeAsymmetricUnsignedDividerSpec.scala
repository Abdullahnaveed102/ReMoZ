/*
 * ReMoZ | quantization | IterativeAsymmetricUnsignedDividerSpec
 *
 * - Match unsigned software division across edge and random inputs.
 * - Reject a zero divisor and accept the next clean request.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies exact 64-by-32 division, stalls, and divide-by-zero recovery. */
class IterativeAsymmetricUnsignedDividerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "IterativeAsymmetricUnsignedDivider"

  it should "match unsigned software division across edge and random inputs" in {
    test(new IterativeAsymmetricUnsignedDivider(64, 32)) { dut =>
      val random = new Random(0x6432D1A1L)
      val dividendMask = (BigInt(1) << 64) - 1
      val divisorMask = (BigInt(1) << 32) - 1
      val requests =
        Seq(
          BigInt(0) -> BigInt(1),
          BigInt(1) -> BigInt(1),
          dividendMask -> BigInt(1),
          dividendMask -> divisorMask,
          dividendMask -> BigInt("80000000", 16),
          BigInt("8000000000000000", 16) -> BigInt(3)
        ) ++ Seq.fill(96) {
          val dividend = BigInt(64, random)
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

        // The asymmetric optimization narrows the arithmetic, not the timing
        // contract: exactly one of the 64 quotient bits advances per cycle.
        for (_ <- 0 until 63) {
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

  it should "reject a zero divisor and accept the next clean request" in {
    test(new IterativeAsymmetricUnsignedDivider(64, 32)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.dividend.poke(BigInt("fedcba9876543210", 16).U)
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

      val dividend = BigInt("fedcba9876543210", 16)
      val divisor = BigInt(37)
      dut.io.in.bits.dividend.poke(dividend.U)
      dut.io.in.bits.divisor.poke(divisor.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 70) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 70)
      dut.io.out.bits.quotient.expect((dividend / divisor).U)
      dut.io.out.bits.remainder.expect((dividend % divisor).U)
      dut.io.error.valid.expect(false.B)
    }
  }
  it should "preserve exact results while advancing multiple quotient bits" in {
    Seq(2, 4).foreach { quotientBitsPerCycle =>
      test(new IterativeAsymmetricUnsignedDivider(
        64, 32, quotientBitsPerCycle
      )) { dut =>
        val random = new Random(0x4D554C54L + quotientBitsPerCycle)
        val cases = Seq(
          BigInt(0) -> BigInt(1),
          BigInt(1) -> BigInt(1),
          ((BigInt(1) << 64) - 1) -> ((BigInt(1) << 32) - 1),
          BigInt("8000000000000000", 16) -> BigInt(3)
        ) ++ Seq.fill(128) {
          val dividend = BigInt(64, random)
          var divisor = BigInt(32, random)
          if (divisor == 0) divisor = 1
          dividend -> divisor
        }

        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.clock.step()

        cases.foreach { case (dividend, divisor) =>
          dut.io.in.bits.dividend.poke(dividend.U)
          dut.io.in.bits.divisor.poke(divisor.U)
          dut.io.in.valid.poke(true.B)
          dut.io.in.ready.expect(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)

          var latency = 0
          while (!dut.io.out.valid.peek().litToBoolean && latency < 70) {
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
            latency += 1
          }
          assert(latency == 64 / quotientBitsPerCycle)
          dut.io.out.bits.quotient.expect((dividend / divisor).U)
          dut.io.out.bits.remainder.expect((dividend % divisor).U)

          // A completed exact result remains stable until the consumer accepts it.
          dut.clock.step(2)
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.quotient.expect((dividend / divisor).U)
          dut.io.out.ready.poke(true.B)
          dut.clock.step()
          dut.io.out.ready.poke(false.B)
        }
      }
    }
  }

  it should "preserve exact 18-by-17 radix-8 results in six cycles" in {
    test(new IterativeAsymmetricUnsignedDivider(18, 17, 3)) { dut =>
      val random = new Random(0x52414438L)
      val maxDividend = (BigInt(1) << 18) - 1
      val maxDivisor = (BigInt(1) << 17) - 1
      val cases = Seq(
        BigInt(0) -> BigInt(1),
        BigInt(1) -> BigInt(1),
        maxDividend -> maxDivisor,
        maxDividend -> BigInt(3)
      ) ++ Seq.fill(192) {
        val dividend = BigInt(18, random)
        var divisor = BigInt(17, random)
        if (divisor == 0) divisor = 1
        dividend -> divisor
      }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      cases.foreach { case (dividend, divisor) =>
        dut.io.in.bits.dividend.poke(dividend.U)
        dut.io.in.bits.divisor.poke(divisor.U)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var latency = 0
        while (!dut.io.out.valid.peek().litToBoolean && latency < 20) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          latency += 1
        }
        assert(latency == 6)
        dut.io.out.bits.quotient.expect((dividend / divisor).U)
        dut.io.out.bits.remainder.expect((dividend % divisor).U)

        dut.clock.step(2)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.quotient.expect((dividend / divisor).U)
        dut.io.out.bits.remainder.expect((dividend % divisor).U)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }
}
