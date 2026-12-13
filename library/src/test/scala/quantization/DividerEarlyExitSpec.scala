/*
 * ReMoZ | quantization | DividerEarlyExitSpec
 *
 * - Preserve the default fixed-iteration schedules.
 * - Bind the alternative without changing request and result semantics.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import modularhwcomp.manifest.IntegerArithmeticContracts
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Same generic shortcuts in scalar and grouped exact unsigned division. */
class DividerEarlyExitSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "optional exact divider early exits"

  private def exercise(nBits: Int, dBits: Int, qpc: Int, enabled: Boolean): Unit = {
    test(new IterativeAsymmetricUnsignedDivider(nBits, dBits, qpc, enabled)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      val random = new Random(830006L + nBits * 100 + qpc)
      val maxN = (BigInt(1) << nBits) - 1
      val maxD = (BigInt(1) << dBits) - 1
      val powers = (0 until dBits).flatMap { bit =>
        val d = BigInt(1) << bit
        Seq(BigInt(0) -> d, d -> d, (d - 1) -> d, maxN -> d)
      }
      val cases = if (nBits == 6) {
        for (n <- 0 until 64; d <- 1 until (1 << dBits)) yield BigInt(n) -> BigInt(d)
      } else powers ++ Seq(maxN -> maxD, maxN -> BigInt(3),
        BigInt(2) -> BigInt(3), BigInt(3) -> BigInt(3)) ++ Seq.fill(128) {
        BigInt(nBits, random) -> (BigInt(dBits, random) max BigInt(1))
      }

      def submit(n: BigInt, d: BigInt): Unit = {
        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.dividend.poke(n.U)
        dut.io.in.bits.divisor.poke(d.U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }
      cases.foreach { case (n, d) =>
        submit(n, d)
        var waited = 0
        while (!dut.io.out.valid.peek().litToBoolean && waited <= nBits + 1) {
          dut.io.error.valid.expect(false.B)
          dut.io.in.ready.expect(false.B)
          dut.clock.step()
          waited += 1
        }
        val shortcut = enabled && (n <= d || (d & (d - 1)) == 0)
        assert(waited == (if (shortcut) 0 else nBits / qpc),
          s"unexpected schedule for $n/$d, qpc=$qpc, early=$enabled: $waited")
        for (_ <- 0 until 1 + random.nextInt(4)) {
          dut.io.out.valid.expect(true.B)
          dut.io.in.ready.expect(false.B)
          dut.io.out.bits.quotient.expect((n / d).U)
          dut.io.out.bits.remainder.expect((n % d).U)
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }

      // Zero is still an error, never accidentally treated as a power of two.
      submit(maxN, 0)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      // Reset must discard either an in-progress division or a held fast result.
      Seq(maxN -> BigInt(3), maxN -> BigInt(1)).foreach { case (n, d) =>
        submit(n, d)
        dut.reset.poke(true.B)
        dut.clock.step()
        dut.reset.poke(false.B)
        dut.io.out.valid.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.io.in.ready.expect(true.B)
      }
      submit(2, 3)
      var recoveryWait = 0
      while (!dut.io.out.valid.peek().litToBoolean && recoveryWait <= nBits + 1) {
        dut.clock.step(); recoveryWait += 1
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.quotient.expect(0.U)
      dut.io.out.bits.remainder.expect(2.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }

  for ((n, d, qpc) <- Seq((6, 3, 1), (6, 3, 3), (6, 6, 1), (6, 6, 2),
      (6, 6, 3), (6, 6, 6), (33, 32, 1),
      (33, 32, 3), (64, 32, 1), (64, 32, 2), (64, 32, 4))) {
    it should s"preserve quotient remainder stalls and reset for $n by $d qpc$qpc" in {
      exercise(n, d, qpc, enabled = true)
    }
  }
  it should "preserve the default fixed-iteration schedules" in {
    exercise(6, 3, 1, enabled = false)
    exercise(6, 3, 3, enabled = false)
  }
  it should "bind the alternative without changing request and result semantics" in {
    val old = IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(33, 32, 1)
    val fast = IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(33, 32, 1, true)
    assert(old.ports == fast.ports)
    assert(old.identity == fast.identity)
    assert(old.elaborationParameters != fast.elaborationParameters)
  }
}
