/*
 * ReMoZ | quantization | IterativeCheckedUnsignedProductToSigned64
 *
 * - Input: in (CheckedUnsignedProductToSigned64Request).
 * - Output: out (CheckedUnsignedProductToSigned64Result).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.StreamStatus

/** One checked reconstruction request: `base + code * step`. */
final class CheckedUnsignedProductToSigned64Request extends Bundle {
  val base = SInt(64.W)
  val code = UInt(64.W)
  val step = UInt(64.W)
}

/** One stable result from the checked iterative reconstruction. */
final class CheckedUnsignedProductToSigned64Result extends Bundle {
  val success = Bool()
  val value = SInt(64.W)
  val status = StreamStatus()
}

/**
  * Iterative checked evaluation of `base + code * step`.
  *
  * The default policy performs exactly 64 one-bit shift/add iterations for a
  * nonzero-step request.  The opt-in `terminateWhenCodeExhausted` policy
  * performs exactly `max(1, bitLength(code))` iterations and enters final
  * validation immediately after the last possible selected term.  Code zero
  * still performs one iteration.  Neither policy contains a combinational
  * 64x64 multiplier.  The unsigned product must fit
  * in `[0, 2^63-1]`, independently of whether a negative base could otherwise
  * bring a larger product back into signed range.  A separate registered
  * terminal phase then checks the final signed-65 sum before narrowing to
  * SInt64, keeping the last shift/add out of the range-validation path.
  * Either arithmetic failure returns ArithmeticOverflow and canonical-zero
  * value.
  *
  * Step zero is outside the inverse format's configuration domain and returns
  * UnsupportedConfig after request acceptance.  It is deliberately distinct
  * from arithmetic overflow because no multiplication was validly requested.
  * One request is in flight at a time.  A reserved output is stable under
  * backpressure, and its retirement cycle cannot accept a replacement request.
  */
class IterativeCheckedUnsignedProductToSigned64(
    val terminateWhenCodeExhausted: Boolean = false
) extends Module {
  private val Iterations = 64
  private val MaximumProduct = (BigInt(1) << 63) - 1
  private val MinimumSigned64 = -(BigInt(1) << 63)
  private val MaximumSigned64 = (BigInt(1) << 63) - 1

  val io = IO(new Bundle {
    val in = Flipped(
      Decoupled(new CheckedUnsignedProductToSigned64Request)
    )
    val out = Decoupled(new CheckedUnsignedProductToSigned64Result)
  })

  private val busyReg = RegInit(false.B)
  private val finalizeReg = RegInit(false.B)
  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new CheckedUnsignedProductToSigned64Result)

  private val baseReg = Reg(SInt(64.W))
  private val codeReg = Reg(UInt(64.W))
  private val shiftedStepReg = Reg(UInt(64.W))
  private val shiftedStepOverflowReg = RegInit(false.B)
  private val productReg = RegInit(0.U(64.W))
  private val productOverflowReg = RegInit(false.B)
  private val iterationReg = RegInit(0.U(6.W))

  io.in.ready := !busyReg && !finalizeReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(io.out.fire) {
    resultValidReg := false.B
  }

  when(io.in.fire) {
    when(io.in.bits.step === 0.U) {
      resultReg.success := false.B
      resultReg.value := 0.S
      resultReg.status := StreamStatus.UnsupportedConfig
      resultValidReg := true.B
    }.otherwise {
      baseReg := io.in.bits.base
      codeReg := io.in.bits.code
      shiftedStepReg := io.in.bits.step
      shiftedStepOverflowReg := false.B
      productReg := 0.U
      productOverflowReg := false.B
      iterationReg := 0.U
      busyReg := true.B
    }
  }

  // The current code LSB selects the current shifted step. Bits shifted out of
  // shiftedStepReg are remembered so a later selected term cannot wrap into a
  // false in-range product. Bit 63 is also forbidden by the 2^63-1 product cap.
  private val selectTerm = codeReg(0)
  private val productSum = productReg +& shiftedStepReg
  private val selectedTermOverflow = selectTerm && (
    shiftedStepOverflowReg ||
      shiftedStepReg(63) ||
      productSum(64) ||
      productSum(63)
  )
  private val nextProductOverflow =
    productOverflowReg || selectedTermOverflow
  private val nextProduct = Mux(
    selectTerm && !nextProductOverflow,
    productSum(63, 0),
    productReg
  )

  // A 65-bit signed value exactly covers every possible SInt64 base plus every
  // legal nonnegative product. Both limits are checked before truncation.
  private val baseWide = baseReg.pad(65)
  private val productWide = Cat(0.U(1.W), productReg).asSInt
  private val candidate = baseWide + productWide
  private val candidateInRange =
    candidate >= MinimumSigned64.S(65.W) &&
      candidate <= MaximumSigned64.S(65.W)

  // codeReg(63, 1) is the unsigned multiplier that remains after the current
  // LSB has been processed. Reaching zero proves that no future selected term
  // exists, so finalization is safe even if unused later step shifts would
  // overflow. The Scala-time choice preserves the fixed baseline exactly.
  private val finishAfterCurrentIteration =
    if (terminateWhenCodeExhausted) codeReg(63, 1) === 0.U
    else iterationReg === (Iterations - 1).U

  when(busyReg) {
    codeReg := codeReg >> 1
    shiftedStepReg := shiftedStepReg << 1
    shiftedStepOverflowReg :=
      shiftedStepOverflowReg || shiftedStepReg(63)
    productReg := nextProduct
    productOverflowReg := nextProductOverflow

    when(finishAfterCurrentIteration) {
      busyReg := false.B
      finalizeReg := true.B
    }.otherwise {
      iterationReg := iterationReg + 1.U
    }
  }

  when(finalizeReg) {
    finalizeReg := false.B
    resultValidReg := true.B
    when(productOverflowReg || productReg > MaximumProduct.U) {
      resultReg.success := false.B
      resultReg.value := 0.S
      resultReg.status := StreamStatus.ArithmeticOverflow
    }.elsewhen(!candidateInRange) {
      resultReg.success := false.B
      resultReg.value := 0.S
      resultReg.status := StreamStatus.ArithmeticOverflow
    }.otherwise {
      resultReg.success := true.B
      resultReg.value := candidate.asUInt(63, 0).asSInt
      resultReg.status := StreamStatus.Success
    }
  }
}

object EmitIterativeCheckedUnsignedProductToSigned64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new IterativeCheckedUnsignedProductToSigned64,
    Array(
      "--target-dir",
      "build/iterative_checked_unsigned_product_to_signed64"
    )
  )
}
