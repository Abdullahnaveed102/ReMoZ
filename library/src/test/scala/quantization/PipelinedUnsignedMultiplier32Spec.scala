/*
 * ReMoZ | quantization | PipelinedUnsignedMultiplier32Spec
 *
 * - Match exact software products for edge and random operands.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies exact products, fixed staging, and stable stalled output. */
class PipelinedUnsignedMultiplier32Spec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PipelinedUnsignedMultiplier32"

  it should "match exact software products for edge and random operands" in {
    test(new PipelinedUnsignedMultiplier32) { dut =>
      val random = new Random(0x3216A11CL)
      val max = (BigInt(1) << 32) - 1
      val requests =
        Seq(
          BigInt(0) -> BigInt(0),
          BigInt(0) -> max,
          BigInt(1) -> max,
          max -> max,
          BigInt("80000000", 16) -> BigInt(3),
          BigInt("ffff0000", 16) -> BigInt("0000ffff", 16)
        ) ++ Seq.fill(128) {
          BigInt(32, random) -> BigInt(32, random)
        }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      requests.foreach { case (operandA, operandB) =>
        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.operandA.poke(operandA.U)
        dut.io.in.bits.operandB.poke(operandB.U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var latency = 0
        while (!dut.io.out.valid.peek().litToBoolean && latency < 5) {
          dut.clock.step()
          latency += 1
        }
        assert(latency == 2)
        val expected = operandA * operandB
        dut.io.out.bits.expect(expected.U)

        // The result must remain stable for any downstream stall.
        val stallCycles = random.nextInt(4)
        (0 until stallCycles).foreach { _ =>
          dut.io.out.ready.poke(false.B)
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.expect(expected.U)
          dut.clock.step()
        }
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }
}
