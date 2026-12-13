/*
 * ReMoZ | quantization | Binary32MulRne
 *
 * - Input: in (Binary32MulRneRequest).
 * - Output: out (Binary32MulRneResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.Decoupled
import hardfloat.{
  MulRawFN, RoundRawFNToRecFN, fNFromRecFN, rawFloatFromRecFN,
  recFNFromFN
}
import hardfloat.consts.{round_near_even, tininess_afterRounding}

/** One binary32 multiplication request using raw IEEE stored words. */
final class Binary32MulRneRequest extends Bundle {
  val lhsBits = UInt(32.W)
  val rhsBits = UInt(32.W)
}

/**
  * Correctly rounded binary32 product and the five standard HardFloat exception
  * flags: invalid, infinite, overflow, underflow, and inexact from MSB to LSB.
  */
final class Binary32MulRneResult extends Bundle {
  val storedBits = UInt(32.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Generic IEEE-binary32 multiplication service.
  *
  * Products use round-to-nearest, ties-to-even, gradual underflow, and tininess
  * detection after rounding. HardFloat supplies IEEE infinity behavior and the
  * canonical quiet-NaN result used by this library profile.
  *
  * A four-stage elastic operand/decode/raw-product/rounding pipeline accepts
  * one request per cycle while the sink advances. A blocked result holds value and
  * exception flags stable and backpressures input. The primitive does not itself
  * implement an interpolation formula, quantizer, error check, or codec.
  */
class Binary32MulRne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32MulRneRequest))
    val out = Decoupled(new Binary32MulRneResult)
  })

  // These are the same semantic stages composed by HardFloat MulRecFN.
  // The raw product register separates multiplication from final rounding.
  private val operandValidReg = RegInit(false.B)
  private val operandReg = Reg(new Binary32MulRneRequest)

  private val decodedLhs = rawFloatFromRecFN(
    8, 24, recFNFromFN(8, 24, operandReg.lhsBits))
  private val decodedRhs = rawFloatFromRecFN(
    8, 24, recFNFromFN(8, 24, operandReg.rhsBits))
  private val decodedValidReg = RegInit(false.B)
  private val decodedLhsReg = Reg(chiselTypeOf(decodedLhs))
  private val decodedRhsReg = Reg(chiselTypeOf(decodedRhs))

  private val multiplyRaw = Module(new MulRawFN(expWidth = 8, sigWidth = 24))
  multiplyRaw.io.a := decodedLhsReg
  multiplyRaw.io.b := decodedRhsReg

  private val rawValidReg = RegInit(false.B)
  private val rawReg = Reg(chiselTypeOf(multiplyRaw.io.rawOut))
  private val invalidReg = Reg(Bool())

  private val round = Module(new RoundRawFNToRecFN(
    expWidth = 8, sigWidth = 24, options = 0))
  round.io.invalidExc := invalidReg
  round.io.infiniteExc := false.B
  round.io.in := rawReg
  round.io.roundingMode := round_near_even
  round.io.detectTininess := tininess_afterRounding

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new Binary32MulRneResult)
  private val resultAdvance = !resultValidReg || io.out.ready
  private val rawAdvance = !rawValidReg || resultAdvance
  private val decodedAdvance = !decodedValidReg || rawAdvance
  private val operandAdvance = !operandValidReg || decodedAdvance

  io.in.ready := operandAdvance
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
    rawValidReg := decodedValidReg
    when(decodedValidReg) {
      rawReg := multiplyRaw.io.rawOut
      invalidReg := multiplyRaw.io.invalidExc
    }
  }
  when(decodedAdvance) {
    decodedValidReg := operandValidReg
    when(operandValidReg) {
      decodedLhsReg := decodedLhs
      decodedRhsReg := decodedRhs
    }
  }
  when(operandAdvance) {
    operandValidReg := io.in.valid
    when(io.in.valid) {
      operandReg := io.in.bits
    }
  }
}

/** Emits the generic binary32 multiplier for standalone inspection. */
object EmitBinary32MulRne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32MulRne,
    Array("--target-dir", "build/binary32_mul_rne")
  )
}
