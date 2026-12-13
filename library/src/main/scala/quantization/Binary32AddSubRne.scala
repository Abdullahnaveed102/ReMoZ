/*
 * ReMoZ | quantization | Binary32AddSubRne
 *
 * - Input: in (Binary32AddSubRneRequest).
 * - Output: out (Binary32AddSubRneResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.Decoupled
import hardfloat.{
  AddRawFN, RoundRawFNToRecFN, fNFromRecFN, rawFloatFromRecFN,
  recFNFromFN
}
import hardfloat.consts.{round_near_even, tininess_afterRounding}

/** One binary32 addition/subtraction request using raw IEEE stored words. */
final class Binary32AddSubRneRequest extends Bundle {
  val lhsBits = UInt(32.W)
  val rhsBits = UInt(32.W)
  val subtract = Bool()
}

/**
  * Correctly rounded binary32 result and the five standard HardFloat exception
  * flags: invalid, infinite, overflow, underflow, and inexact from MSB to LSB.
  */
final class Binary32AddSubRneResult extends Bundle {
  val storedBits = UInt(32.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Generic IEEE-binary32 add/subtract service.
  *
  * The operation is evaluated with round-to-nearest, ties-to-even and gradual
  * underflow with tininess detected after rounding. A false subtract flag
  * computes lhs + rhs; a true subtract flag computes lhs - rhs. HardFloat
  * supplies the IEEE exceptional-value behavior and canonical quiet-NaN result
  * used by this library profile.
  *
  * A two-stage elastic raw-arithmetic/rounding pipeline accepts one request per
  * cycle while the sink advances. If the result is stalled, both the result and exception flags
  * remain stable and upstream backpressure prevents transaction loss. This is a
  * reusable arithmetic primitive only; it makes no prediction, quantization,
  * error-bound, or compression claim by itself.
  */
class Binary32AddSubRne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32AddSubRneRequest))
    val out = Decoupled(new Binary32AddSubRneResult)
  })

  // These are the same semantic stages composed by HardFloat AddRecFN.
  // Retaining the raw result cuts normalization from final rounding.
  private val addRaw = Module(new AddRawFN(expWidth = 8, sigWidth = 24))
  addRaw.io.subOp := io.in.bits.subtract
  addRaw.io.a := rawFloatFromRecFN(
    8, 24, recFNFromFN(8, 24, io.in.bits.lhsBits))
  addRaw.io.b := rawFloatFromRecFN(
    8, 24, recFNFromFN(8, 24, io.in.bits.rhsBits))
  addRaw.io.roundingMode := round_near_even

  private val rawValidReg = RegInit(false.B)
  private val rawReg = Reg(chiselTypeOf(addRaw.io.rawOut))
  private val invalidReg = Reg(Bool())

  private val round = Module(new RoundRawFNToRecFN(
    expWidth = 8, sigWidth = 24, options = 0))
  round.io.invalidExc := invalidReg
  round.io.infiniteExc := false.B
  round.io.in := rawReg
  round.io.roundingMode := round_near_even
  round.io.detectTininess := tininess_afterRounding

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new Binary32AddSubRneResult)
  private val resultAdvance = !resultValidReg || io.out.ready
  private val rawAdvance = !rawValidReg || resultAdvance

  io.in.ready := rawAdvance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(resultAdvance) {
    resultValidReg := rawValidReg
    when(rawValidReg) {
      resultReg.storedBits := fNFromRecFN(8, 24, round.io.out)
      resultReg.exceptionFlags := round.io.exceptionFlags
    }
  }
  when(rawAdvance) {
    rawValidReg := io.in.valid
    when(io.in.valid) {
      rawReg := addRaw.io.rawOut
      invalidReg := addRaw.io.invalidExc
    }
  }
}

/** Emits the generic binary32 add/subtract service for standalone inspection. */
object EmitBinary32AddSubRne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32AddSubRne,
    Array("--target-dir", "build/binary32_add_sub_rne")
  )
}
