/*
 * ReMoZ | adapters | Binary32ToSignedInt64Rna, SignedInt64ToBinary32Rne
 *
 * Convert between binary32 and signed 64-bit integers.
 * - Float to integer: round ties away from zero and check the range.
 * - Integer to float: round ties to even and report IEEE exceptions.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.{Cat, Decoupled, PriorityEncoder, Reverse}
import hardfloat.{RecFNToIN, recFNFromFN}
import hardfloat.consts.round_near_maxMag

/** One raw IEEE-binary32 operand for signed-int64 nearest-away conversion. */
final class Binary32ToSignedInt64RnaRequest extends Bundle {
  val storedBits = UInt(32.W)
}

/** Checked two's-complement signed-int64 nearest-away conversion result. */
final class Binary32ToSignedInt64RnaResult extends Bundle {
  val valueBits = UInt(64.W)
  val isValid = Bool()
  val inexact = Bool()
}

/**
  * Reusable finite binary32 to signed-int64 nearest/ties-away conversion.
  *
  * This is the integer rounding rule used by MGARD's LinearQuantizer after its
  * binary32 coefficient/quantum division. Both signed zeros are accepted as
  * integer zero. NaNs, infinities, and values outside signed-int64 are rejected
  * with canonical-zero payload and flags. Separate elastic request and result
  * stages isolate caller selection and retain results under backpressure.
  */
class Binary32ToSignedInt64Rna extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32ToSignedInt64RnaRequest))
    val out = Decoupled(new Binary32ToSignedInt64RnaResult)
  })

  private val requestValidReg = RegInit(false.B)
  private val requestReg = Reg(new Binary32ToSignedInt64RnaRequest)
  private val convert = Module(new RecFNToIN(
    expWidth = 8,
    sigWidth = 24,
    intWidth = 64))
  convert.io.in := recFNFromFN(8, 24, requestReg.storedBits)
  convert.io.roundingMode := round_near_maxMag
  convert.io.signedOut := true.B

  private val finite = requestReg.storedBits(30, 23) =/= 255.U
  private val invalid = convert.io.intExceptionFlags(2)
  private val overflow = convert.io.intExceptionFlags(1)
  private val accepted = finite && !invalid && !overflow
  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new Binary32ToSignedInt64RnaResult)
  private val advance = !resultValidReg || io.out.ready
  private val requestAdvance = !requestValidReg || advance

  io.in.ready := requestAdvance
  io.out.valid := resultValidReg
  io.out.bits := resultReg
  when(advance) {
    resultValidReg := requestValidReg
    when(requestValidReg) {
      resultReg.valueBits := Mux(accepted, convert.io.out, 0.U)
      resultReg.isValid := accepted
      resultReg.inexact := accepted && convert.io.intExceptionFlags(0)
    }
  }
  when(requestAdvance) {
    requestValidReg := io.in.valid
    when(io.in.valid) {
      requestReg := io.in.bits
    }
  }
}

/** One signed-int64 operand for nearest-even binary32 conversion. */
final class SignedInt64ToBinary32RneRequest extends Bundle {
  val valueBits = UInt(64.W)
}

/** Binary32 result and the standard five IEEE conversion flags. */
final class SignedInt64ToBinary32RneResult extends Bundle {
  val storedBits = UInt(32.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Reusable signed-int64 to IEEE-binary32 nearest/ties-even conversion.
  *
  * Every signed-int64 input has a finite result; magnitudes above 2^24 may be
  * inexact and expose the IEEE inexact flag. This explicit conversion is
  * the first stage of MGARD coefficient dequantization but has no codec- or
  * error-bound semantics by itself. Four elastic stages isolate magnitude,
  * leading-bit detection, alignment, and nearest-even packing while retaining
  * one input per cycle under an accepting consumer.
  */
class SignedInt64ToBinary32Rne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SignedInt64ToBinary32RneRequest))
    val out = Decoupled(new SignedInt64ToBinary32RneResult)
  })

  private val magnitudeValidReg = RegInit(false.B)
  private val magnitudeReg = Reg(UInt(64.W))
  private val magnitudeSignReg = Reg(Bool())
  private val msbValidReg = RegInit(false.B)
  private val msbMagnitudeReg = Reg(UInt(64.W))
  private val msbSignReg = Reg(Bool())
  private val msbIndexReg = Reg(UInt(6.W))
  private val alignedValidReg = RegInit(false.B)
  private val alignedSignReg = Reg(Bool())
  private val alignedZeroReg = Reg(Bool())
  private val alignedExponentReg = Reg(UInt(8.W))
  private val alignedSignificandReg = Reg(UInt(24.W))
  private val alignedRoundBitReg = Reg(Bool())
  private val alignedStickyReg = Reg(Bool())

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new SignedInt64ToBinary32RneResult)
  private val resultAdvance = !resultValidReg || io.out.ready
  private val alignedAdvance = !alignedValidReg || resultAdvance
  private val msbAdvance = !msbValidReg || alignedAdvance
  private val magnitudeAdvance = !magnitudeValidReg || msbAdvance

  io.in.ready := magnitudeAdvance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(resultAdvance) {
    resultValidReg := alignedValidReg
    when(alignedValidReg) {
      val increment = alignedRoundBitReg &&
        (alignedStickyReg || alignedSignificandReg(0))
      val rounded = Cat(0.U(1.W), alignedSignificandReg) + increment
      val carry = rounded(24)
      val exponent = alignedExponentReg + carry
      val fraction = Mux(carry, 0.U(23.W), rounded(22, 0))
      resultReg.storedBits := Mux(
        alignedZeroReg,
        0.U,
        Cat(alignedSignReg, exponent, fraction))
      resultReg.exceptionFlags := Cat(
        0.U(4.W), alignedRoundBitReg || alignedStickyReg)
    }
  }

  when(alignedAdvance) {
    alignedValidReg := msbValidReg
    when(msbValidReg) {
      val isZero = !msbMagnitudeReg.orR
      val shiftRight = msbIndexReg > 23.U
      val rightAmount = msbIndexReg - 23.U
      val leftAmount = 23.U - msbIndexReg
      val rightAligned = msbMagnitudeReg >> rightAmount
      val leftAligned = msbMagnitudeReg << leftAmount
      val discarded = msbMagnitudeReg << (64.U - rightAmount)
      alignedSignReg := msbSignReg
      alignedZeroReg := isZero
      alignedExponentReg := Cat(0.U(2.W), msbIndexReg) + 127.U(8.W)
      alignedSignificandReg := Mux(
        shiftRight, rightAligned(23, 0), leftAligned(23, 0))
      alignedRoundBitReg := shiftRight && discarded(63)
      alignedStickyReg := shiftRight && discarded(62, 0).orR
    }
  }

  when(msbAdvance) {
    msbValidReg := magnitudeValidReg
    when(magnitudeValidReg) {
      msbMagnitudeReg := magnitudeReg
      msbSignReg := magnitudeSignReg
      msbIndexReg := 63.U - PriorityEncoder(Reverse(magnitudeReg))
    }
  }

  when(magnitudeAdvance) {
    magnitudeValidReg := io.in.valid
    when(io.in.valid) {
      val sign = io.in.bits.valueBits(63)
      magnitudeSignReg := sign
      magnitudeReg := Mux(
        sign,
        (~io.in.bits.valueBits).asUInt + 1.U(64.W),
        io.in.bits.valueBits)
    }
  }
}

object EmitBinary32ToSignedInt64Rna extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32ToSignedInt64Rna,
    Array("--target-dir", "build/binary32_to_signed_int64_rna"))
}

object EmitSignedInt64ToBinary32Rne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SignedInt64ToBinary32Rne,
    Array("--target-dir", "build/signed_int64_to_binary32_rne"))
}
