/*
 * ReMoZ | experiments | Fp32MultiplySlotSubstitutionSpec
 *
 * - Expose identical numeric port semantics despite distinct architecture parameters.
 * - Retain exact products, flags, and stalled results when the slot is swapped.
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.util.Decoupled
import chiseltest._
import modularhwcomp.manifest.{Binary32MulRneContracts, Binary32MulRneIterativeContracts}
import modularhwcomp.manifest.schema.TypeCompatibility
import modularhwcomp.quantization.{Binary32MulRne, Binary32MulRneIterative, Binary32MulRneRequest, Binary32MulRneResult}
import org.scalatest.flatspec.AnyFlatSpec

/**
  * A deliberately small compressor-arithmetic service slot. It tests a real
  * architectural substitution without changing or making performance claims
  * about an established complete codec. Both implementations are in the FP32
  * reference hierarchy census; the iterative one serves all four families.
  */
private class Fp32MultiplySlot(useIterative: Boolean) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32MulRneRequest))
    val out = Decoupled(new Binary32MulRneResult)
  })
  if (useIterative) {
    val arithmetic = Module(new Binary32MulRneIterative)
    arithmetic.io.in <> io.in
    io.out <> arithmetic.io.out
  } else {
    val arithmetic = Module(new Binary32MulRne)
    arithmetic.io.in <> io.in
    io.out <> arithmetic.io.out
  }
}

class Fp32MultiplySlotSubstitutionSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FP32 multiplier service-slot substitution"

  private val inputs = Vector(
    (0x3fc00000L, 0x40000000L), // 1.5 * 2
    (0xbfc00000L, 0x3f000000L), // signed finite
    (0x00000001L, 0x40000000L), // subnormal
    (0x7f7fffffL, 0x40000000L), // overflow
    (0x7f800000L, 0x00000000L), // invalid infinity * zero
    (0x7fc12345L, 0x3f800000L)  // canonical NaN
  )

  private def run(iterative: Boolean): Vector[(BigInt, BigInt)] = {
    val observed = Vector.newBuilder[(BigInt, BigInt)]
    test(new Fp32MultiplySlot(iterative)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      inputs.foreach { case (lhs, rhs) =>
        dut.io.in.bits.lhsBits.poke(lhs.U)
        dut.io.in.bits.rhsBits.poke(rhs.U)
        dut.io.in.valid.poke(true.B)
        var waitInput = 0
        while (!dut.io.in.ready.peek().litToBoolean && waitInput < 80) {
          dut.clock.step()
          waitInput += 1
        }
        assert(waitInput < 80)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        var waitOutput = 0
        while (!dut.io.out.valid.peek().litToBoolean && waitOutput < 80) {
          dut.clock.step()
          waitOutput += 1
        }
        assert(waitOutput < 80)
        val result = (
          dut.io.out.bits.storedBits.peek().litValue,
          dut.io.out.bits.exceptionFlags.peek().litValue)
        for (_ <- 0 until 3) {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.storedBits.expect(result._1.U)
          dut.io.out.bits.exceptionFlags.expect(result._2.U)
          dut.clock.step()
        }
        observed += result
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
    observed.result()
  }

  it should "expose identical numeric port semantics despite distinct architecture parameters" in {
    val pipelined = Binary32MulRneContracts.service
    val iterative = Binary32MulRneIterativeContracts.service
    assert(pipelined.identity == iterative.identity)
    assert(pipelined.numericOperationPolicy == iterative.numericOperationPolicy)
    assert(pipelined.ports.map(_.semantics) == iterative.ports.map(_.semantics))
    assert(pipelined.ports.map(_.payload) == iterative.ports.map(_.payload))
    assert(TypeCompatibility.ports(pipelined.outputs.head, iterative.inputs.head)
      .isInstanceOf[TypeCompatibility.Incompatible]) // result is not another request
  }

  it should "retain exact products, flags, and stalled results when the slot is swapped" in {
    assert(run(iterative = false) == run(iterative = true))
  }
}
