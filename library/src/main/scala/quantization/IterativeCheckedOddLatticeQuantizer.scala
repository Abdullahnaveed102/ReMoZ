/*
 * ReMoZ | quantization | IterativeCheckedOddLatticeQuantizer
 *
 * - Input: in (CheckedOddLatticeQuantizerRequest).
 * - Output: out (CheckedOddLatticeQuantizerResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.StreamStatus

/** One exact checked nearest-odd-lattice request. */
final class CheckedOddLatticeQuantizerRequest extends Bundle {
  val value = SInt(64.W)
  val base = SInt(64.W)
  val radius = UInt(63.W)
  val step = UInt(64.W)
}

/** One checked lattice code and its exact reconstructed representative. */
final class CheckedOddLatticeQuantizerResult extends Bundle {
  val success = Bool()
  val code = UInt(64.W)
  val reconstructed = SInt(64.W)
  val status = StreamStatus()
}

/**
  * Checked nearest quantization onto `base + code * (2*radius+1)`.
  *
  * A valid request requires a nonzero odd step exactly equal to `2*radius+1`
  * and a nonnegative signed-65 `value-base` that fits UInt64. The existing
  * [[IterativeUnsignedDivider]] performs the UInt64 quotient/remainder in 64
  * one-bit restoring iterations; this module contains no combinational `/` or
  * 64x64 `*` datapath. Since the step is odd, remainder `<= radius` rounds down
  * and remainder `> radius` rounds up without a midpoint tie.
  *
  * The reconstructed unsigned product is formed without multiplication as
  * `delta-remainder` or `delta+(step-remainder)`. It must fit `[0,2^63-1]`,
  * after which signed-65 `base+product` must fit SInt64. Configuration faults
  * are UnsupportedConfig, a negative delta is MalformedStream, and checked
  * arithmetic failures are ArithmeticOverflow. Every failure result uses
  * canonical-zero code and reconstructed value.
  */
class IterativeCheckedOddLatticeQuantizer extends Module {
  private val MaximumProduct = (BigInt(1) << 63) - 1
  private val MinimumSigned64 = -(BigInt(1) << 63)
  private val MaximumSigned64 = (BigInt(1) << 63) - 1

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new CheckedOddLatticeQuantizerRequest))
    val out = Decoupled(new CheckedOddLatticeQuantizerResult)
  })

  private val divider = Module(new IterativeUnsignedDivider(64))

  private val activeReg = RegInit(false.B)
  private val localResultValidReg = RegInit(false.B)
  private val localResultReg = Reg(new CheckedOddLatticeQuantizerResult)
  private val baseReg = Reg(SInt(64.W))
  private val deltaReg = Reg(UInt(64.W))
  private val radiusReg = Reg(UInt(63.W))
  private val stepReg = Reg(UInt(64.W))

  private val expectedStep = Cat(io.in.bits.radius, 1.U(1.W))
  private val configurationValid =
    io.in.bits.step =/= 0.U &&
      io.in.bits.step(0) &&
      io.in.bits.step === expectedStep

  // Two SInt64 values differ by at most 2^64-1 in magnitude, which fits this
  // signed-65 subtraction exactly. A nonnegative result therefore fits UInt64.
  private val deltaWide =
    io.in.bits.value.pad(65) - io.in.bits.base.pad(65)
  private val deltaNonnegative = deltaWide >= 0.S
  private val requestInDomain = configurationValid && deltaNonnegative

  io.in.ready := !activeReg && !localResultValidReg && Mux(
    requestInDomain,
    divider.io.in.ready,
    true.B
  )

  divider.io.in.valid :=
    io.in.valid && !activeReg && !localResultValidReg && requestInDomain
  divider.io.in.bits.dividend := deltaWide.asUInt(63, 0)
  divider.io.in.bits.divisor := io.in.bits.step

  when(io.in.fire) {
    when(!configurationValid) {
      localResultReg.success := false.B
      localResultReg.code := 0.U
      localResultReg.reconstructed := 0.S
      localResultReg.status := StreamStatus.UnsupportedConfig
      localResultValidReg := true.B
    }.elsewhen(!deltaNonnegative) {
      localResultReg.success := false.B
      localResultReg.code := 0.U
      localResultReg.reconstructed := 0.S
      localResultReg.status := StreamStatus.MalformedStream
      localResultValidReg := true.B
    }.otherwise {
      assert(divider.io.in.fire, "valid lattice request did not enter divider")
      baseReg := io.in.bits.base
      deltaReg := deltaWide.asUInt(63, 0)
      radiusReg := io.in.bits.radius
      stepReg := io.in.bits.step
      activeReg := true.B
    }
  }

  private val quotient = divider.io.out.bits.quotient
  private val remainder = divider.io.out.bits.remainder
  private val roundUp = remainder > radiusReg.pad(64)
  private val roundedCode = quotient +& roundUp
  private val codeOverflow = roundedCode(64)

  private val roundedDownProduct = deltaReg - remainder
  private val roundUpCorrection = stepReg - remainder
  private val roundedUpProduct = deltaReg +& roundUpCorrection
  private val product = Mux(
    roundUp,
    roundedUpProduct,
    Cat(0.U(1.W), roundedDownProduct)
  )
  private val productOverflow = product > MaximumProduct.U(65.W)

  private val productSigned = Cat(0.U(1.W), product(63, 0)).asSInt
  private val reconstructedWide = baseReg.pad(65) + productSigned
  private val reconstructedInRange =
    reconstructedWide >= MinimumSigned64.S(65.W) &&
      reconstructedWide <= MaximumSigned64.S(65.W)
  private val arithmeticOverflow =
    codeOverflow || productOverflow || !reconstructedInRange

  private val iterativeResult = Wire(new CheckedOddLatticeQuantizerResult)
  iterativeResult.success := !arithmeticOverflow
  iterativeResult.code := Mux(
    arithmeticOverflow,
    0.U,
    roundedCode(63, 0)
  )
  iterativeResult.reconstructed := Mux(
    arithmeticOverflow,
    0.S,
    reconstructedWide.asUInt(63, 0).asSInt
  )
  iterativeResult.status := Mux(
    arithmeticOverflow,
    StreamStatus.ArithmeticOverflow,
    StreamStatus.Success
  )

  io.out.valid := localResultValidReg || (activeReg && divider.io.out.valid)
  io.out.bits := Mux(localResultValidReg, localResultReg, iterativeResult)
  divider.io.out.ready :=
    activeReg && !localResultValidReg && io.out.ready

  when(io.out.fire) {
    when(localResultValidReg) {
      localResultValidReg := false.B
    }.otherwise {
      activeReg := false.B
    }
  }

  // A zero divisor can never be launched because configuration validation is
  // performed before the child handshake.
  assert(!divider.io.error.valid, "validated odd lattice launched zero step")
}

object EmitIterativeCheckedOddLatticeQuantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new IterativeCheckedOddLatticeQuantizer,
    Array(
      "--target-dir",
      "build/iterative_checked_odd_lattice_quantizer"
    )
  )
}
