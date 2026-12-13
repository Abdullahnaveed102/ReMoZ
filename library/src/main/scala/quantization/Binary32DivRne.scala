/*
 * ReMoZ | quantization | Binary32DivRne
 *
 * - Input: in (Binary32DivRneRequest).
 * - Output: out (Binary32DivRneResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.Decoupled
import hardfloat.{
  DivSqrtRecFNToRaw_small, RoundRawFNToRecFN, fNFromRecFN, recFNFromFN
}
import hardfloat.consts.{
  round_near_even,
  tininess_afterRounding
}

/** One binary32 division request using raw IEEE stored words. */
final class Binary32DivRneRequest extends Bundle {
  val numeratorBits = UInt(32.W)
  val denominatorBits = UInt(32.W)
}

/**
  * Correctly rounded binary32 quotient and the five standard HardFloat
  * exception flags: invalid, infinite, overflow, underflow, and inexact.
  */
final class Binary32DivRneResult extends Bundle {
  val storedBits = UInt(32.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Iterative IEEE-binary32 divide service.
  *
  * Division uses round-to-nearest, ties-to-even, gradual underflow, and tininess
  * detection after rounding. The selected HardFloat implementation resolves one
  * quotient bit per busy cycle. An elastic raw-result register separates that
  * recurrence from final IEEE rounding, and a second elastic register protects
  * the rounded result under arbitrary output stalls. One transaction is in
  * flight at a time.
  *
  * This is reusable floating arithmetic. It does not floor the quotient,
  * derive an SZ3 index, prove an error bound, or define a codec format.
  */
class Binary32DivRne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32DivRneRequest))
    val out = Decoupled(new Binary32DivRneResult)
  })

  private val divide = Module(new DivSqrtRecFNToRaw_small(
    expWidth = 8,
    sigWidth = 24,
    options = 0
  ))
  private val activeReg = RegInit(false.B)
  private val requestValidReg = RegInit(false.B)
  private val requestReg = Reg(new Binary32DivRneRequest)
  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new Binary32DivRneResult)
  private val rawValidReg = RegInit(false.B)
  private val rawReg = Reg(chiselTypeOf(divide.io.rawOut))
  private val rawRoundingModeReg = Reg(UInt(3.W))
  private val rawInvalidReg = Reg(Bool())
  private val rawInfiniteReg = Reg(Bool())

  private val round = Module(new RoundRawFNToRecFN(
    expWidth = 8, sigWidth = 24, options = 0))
  round.io.invalidExc := rawInvalidReg
  round.io.infiniteExc := rawInfiniteReg
  round.io.in := rawReg
  round.io.roundingMode := rawRoundingModeReg
  round.io.detectTininess := tininess_afterRounding


  private val resultSlotAvailable = !resultValidReg || io.out.ready
  private val rawAdvance = !rawValidReg || resultSlotAvailable
  private val launchReady = !activeReg && rawAdvance

  divide.io.inValid := requestValidReg && launchReady
  divide.io.sqrtOp := false.B
  divide.io.a := recFNFromFN(8, 24, requestReg.numeratorBits)
  divide.io.b := recFNFromFN(8, 24, requestReg.denominatorBits)
  divide.io.roundingMode := round_near_even

  io.in.ready := !requestValidReg && launchReady
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(resultSlotAvailable) {
    resultValidReg := rawValidReg
    when(rawValidReg) {
      resultReg.storedBits := fNFromRecFN(8, 24, round.io.out)
      resultReg.exceptionFlags := round.io.exceptionFlags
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
    assert(activeReg, "binary32 divider produced a result without an owner")
    assert(rawAdvance, "binary32 divider must not overwrite a raw quotient")
    activeReg := false.B
  }
  assert(!divide.io.rawOutValid_sqrt,
    "binary32 division wrapper must never launch a square-root operation")
}

/** Emits the generic iterative binary32 divider for standalone inspection. */
object EmitBinary32DivRne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32DivRne,
    Array("--target-dir", "build/binary32_div_rne")
  )
}
