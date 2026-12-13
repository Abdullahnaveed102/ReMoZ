/*
 * ReMoZ | quantization | Binary64DivRne
 *
 * - Input: in (Binary64DivRneRequest).
 * - Output: out (Binary64DivRneResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.Decoupled
import hardfloat.{
  DivSqrtRecFNToRaw_small, RoundRawFNToRecFN, fNFromRecFN, recFNFromFN
}
import hardfloat.consts.{round_near_even, tininess_afterRounding}

/** One binary64 division request using raw IEEE stored words. */
final class Binary64DivRneRequest extends Bundle {
  val numeratorBits = UInt(64.W)
  val denominatorBits = UInt(64.W)
}

/** Correctly rounded binary64 quotient and standard IEEE exception flags. */
final class Binary64DivRneResult extends Bundle {
  val storedBits = UInt(64.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Reusable compact iterative IEEE-binary64 divider.
  *
  * The service uses nearest-ties-even rounding, gradual underflow, and
  * tininess detection after rounding. HardFloat's compact recurrence resolves
  * one quotient bit per busy cycle, avoiding a wide binary64 multiply-add
  * datapath. An elastic raw-result register separates recurrence from final
  * IEEE rounding, and a second elastic register retains the rounded result
  * under arbitrary output backpressure. Exactly one transaction is in flight
  * at a time. This is generic numeric infrastructure; it does not encode SZp
  * policy.
  */
class Binary64DivRne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary64DivRneRequest))
    val out = Decoupled(new Binary64DivRneResult)
  })

  private val divide = Module(new DivSqrtRecFNToRaw_small(
    expWidth = 11,
    sigWidth = 53,
    options = 0
  ))
  private val activeReg = RegInit(false.B)
  private val requestValidReg = RegInit(false.B)
  private val requestReg = Reg(new Binary64DivRneRequest)
  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new Binary64DivRneResult)
  private val rawValidReg = RegInit(false.B)
  private val rawReg = Reg(chiselTypeOf(divide.io.rawOut))
  private val rawRoundingModeReg = Reg(UInt(3.W))
  private val rawInvalidReg = Reg(Bool())
  private val rawInfiniteReg = Reg(Bool())

  private val round = Module(new RoundRawFNToRecFN(
    expWidth = 11, sigWidth = 53, options = 0))
  round.io.invalidExc := rawInvalidReg
  round.io.infiniteExc := rawInfiniteReg
  round.io.in := rawReg
  round.io.roundingMode := rawRoundingModeReg
  round.io.detectTininess := tininess_afterRounding

  private val roundedValidReg = RegInit(false.B)
  private val roundedRecReg = Reg(chiselTypeOf(round.io.out))
  private val roundedFlagsReg = Reg(UInt(5.W))


  private val resultSlotAvailable = !resultValidReg || io.out.ready
  private val roundedAdvance = !roundedValidReg || resultSlotAvailable
  private val rawAdvance = !rawValidReg || roundedAdvance
  private val launchReady = !activeReg && rawAdvance

  divide.io.inValid := requestValidReg && launchReady
  divide.io.sqrtOp := false.B
  divide.io.a := recFNFromFN(11, 53, requestReg.numeratorBits)
  divide.io.b := recFNFromFN(11, 53, requestReg.denominatorBits)
  divide.io.roundingMode := round_near_even

  io.in.ready := !requestValidReg && launchReady
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(resultSlotAvailable) {
    resultValidReg := roundedValidReg
    when(roundedValidReg) {
      resultReg.storedBits := fNFromRecFN(11, 53, roundedRecReg)
      resultReg.exceptionFlags := roundedFlagsReg
    }
  }
  when(roundedAdvance) {
    roundedValidReg := rawValidReg
    when(rawValidReg) {
      roundedRecReg := round.io.out
      roundedFlagsReg := round.io.exceptionFlags
    }
  }
  when(rawAdvance) {
    rawValidReg := divide.io.rawOutValid_div
    when(divide.io.rawOutValid_div) {
      rawReg := divide.io.rawOut
      rawRoundingModeReg := divide.io.roundingModeOut
      rawInvalidReg := divide.io.invalidExc
      rawInfiniteReg := divide.io.infiniteExc
    }
  }
  when(io.in.fire) {
    requestReg := io.in.bits
    requestValidReg := true.B
  }
  when(divide.io.inValid && divide.io.inReady) {
    requestValidReg := false.B
    activeReg := true.B
  }
  when(divide.io.rawOutValid_div) {
    assert(activeReg, "binary64 divider produced a result without an owner")
    assert(rawAdvance, "binary64 divider must not overwrite a raw quotient")
    activeReg := false.B
  }
  assert(!divide.io.rawOutValid_sqrt,
    "binary64 division wrapper must never launch a square-root operation")
}

object EmitBinary64DivRne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary64DivRne,
    Array("--target-dir", "build/binary64_div_rne")
  )
}
