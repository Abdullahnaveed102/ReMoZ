/*
 * ReMoZ | adapters | Binary64ToSignedInt64Rne, UnsignedInt64ToBinary64Rne
 *
 * One raw IEEE-binary64 operand for checked nearest-even conversion.
 * - Definitions: Binary64ToSignedInt64RneRequest, Binary64ToSignedInt64RneResult,
 *   Binary64ToSignedInt64Rne.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.{Cat, Decoupled}
import hardfloat.{INToRecFN, RecFNToIN, fNFromRecFN, recFNFromFN}
import hardfloat.consts.{round_near_even, tininess_afterRounding}

/** One raw IEEE-binary64 operand for checked nearest-even conversion. */
final class Binary64ToSignedInt64RneRequest extends Bundle {
  val storedBits = UInt(64.W)
}

/** Checked signed-int64 nearest-even result. */
final class Binary64ToSignedInt64RneResult extends Bundle {
  val valueBits = UInt(64.W)
  val isValid = Bool()
  val inexact = Bool()
}

/**
  * Reusable IEEE-binary64 to signed-int64 nearest-ties-even conversion.
  *
  * This is the hardware equivalent of `llrint` under `FE_TONEAREST`, used by
  * SPERR's mid-tread quantizer but deliberately published as generic numeric
  * infrastructure. Finite in-range values, including both signed zeros, are
  * accepted. NaNs, infinities, and values outside signed-int64 are rejected
  * with a canonical-zero payload. The one-entry elastic result remains stable
  * under arbitrary backpressure.
  */
class Binary64ToSignedInt64Rne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary64ToSignedInt64RneRequest))
    val out = Decoupled(new Binary64ToSignedInt64RneResult)
  })

  private object State extends ChiselEnum {
    val Idle, ShiftLeft, ShiftRight, Output = Value
  }
  private val state = RegInit(State.Idle)
  private val resultReg = Reg(new Binary64ToSignedInt64RneResult)
  private val signReg = Reg(Bool())
  private val workReg = Reg(UInt(64.W))
  private val shiftRemainingReg = Reg(UInt(6.W))
  private val discardedStickyReg = Reg(Bool())

  io.in.ready := state === State.Idle
  io.out.valid := state === State.Output
  io.out.bits := resultReg

  /** Publish one range-checked sign/magnitude result. */
  private def finish(
      sign: Bool,
      magnitude: UInt,
      inexact: Bool): Unit = {
    val positiveLimit = ((BigInt(1) << 63) - 1).U(64.W)
    val negativeLimit = (BigInt(1) << 63).U(64.W)
    val magnitude64 = Wire(UInt(64.W))
    magnitude64 := magnitude
    val accepted = Mux(sign, magnitude64 <= negativeLimit,
      magnitude64 <= positiveLimit)
    val negativeBits = (~magnitude64).asUInt + 1.U(64.W)
    resultReg.valueBits := Mux(accepted,
      Mux(sign, negativeBits(63, 0), magnitude64), 0.U)
    resultReg.isValid := accepted
    resultReg.inexact := accepted && inexact
    state := State.Output
  }

  private def reject(): Unit = {
    resultReg.valueBits := 0.U
    resultReg.isValid := false.B
    resultReg.inexact := false.B
    state := State.Output
  }

  when(state === State.Idle && io.in.fire) {
    val raw = io.in.bits.storedBits
    val sign = raw(63)
    val exponent = raw(62, 52)
    val fraction = raw(51, 0)
    val significand = Cat(0.U(11.W), 1.U(1.W), fraction)

    signReg := sign
    discardedStickyReg := false.B

    when(exponent === "h7ff".U) {
      // NaNs and infinities are outside this adapter's finite domain.
      reject()
    }.elsewhen(exponent === 0.U) {
      // Zero is exact; every nonzero subnormal has magnitude below 0.5.
      finish(sign, 0.U, fraction.orR)
    }.elsewhen(exponent < 1022.U) {
      // Normal magnitudes below 0.5 round to signed integer zero.
      finish(sign, 0.U, true.B)
    }.elsewhen(exponent === 1022.U) {
      // [0.5, 1): exact 0.5 ties to even zero, all larger values round to one.
      finish(sign, Mux(fraction.orR, 1.U, 0.U), true.B)
    }.elsewhen(exponent > 1086.U) {
      reject()
    }.elsewhen(exponent === 1086.U) {
      // Only exactly -2^63 is representable at unbiased exponent 63.
      when(sign && !fraction.orR) {
        finish(sign, (BigInt(1) << 63).U, false.B)
      }.otherwise {
        reject()
      }
    }.elsewhen(exponent >= 1075.U) {
      val shift = exponent - 1075.U
      when(shift === 0.U) {
        finish(sign, significand, false.B)
      }.otherwise {
        workReg := significand
        shiftRemainingReg := shift
        state := State.ShiftLeft
      }
    }.otherwise {
      // Discard least-significant bits one per cycle. The final discarded bit
      // is the guard bit; all earlier discarded bits form sticky.
      workReg := significand
      shiftRemainingReg := 1075.U - exponent
      state := State.ShiftRight
    }
  }

  when(state === State.ShiftLeft) {
    val shifted = (workReg << 1)(63, 0)
    when(shiftRemainingReg === 1.U) {
      finish(signReg, shifted, false.B)
    }.otherwise {
      workReg := shifted
      shiftRemainingReg := shiftRemainingReg - 1.U
    }
  }

  when(state === State.ShiftRight) {
    val shifted = Cat(0.U(1.W), workReg(63, 1))
    when(shiftRemainingReg === 1.U) {
      val guard = workReg(0)
      val roundUp = guard && (discardedStickyReg || shifted(0))
      val rounded = shifted + roundUp
      finish(signReg, rounded(63, 0), guard || discardedStickyReg)
    }.otherwise {
      discardedStickyReg := discardedStickyReg || workReg(0)
      workReg := shifted
      shiftRemainingReg := shiftRemainingReg - 1.U
    }
  }

  when(state === State.Output && io.out.fire) {
    state := State.Idle
  }
}

/**
  * Throughput-oriented implementation of the exact
  * [[Binary64ToSignedInt64Rne]] contract.
  *
  * The scalar baseline shifts one bit per cycle and is intentionally small,
  * but its service interval depends on the operand exponent.  This alternative
  * uses an explicit decode/align/round pipeline. It therefore accepts one
  * request per cycle under an accepting consumer while retaining canonical
  * rejection, nearest-ties-even rounding, and arbitrary output backpressure.
  * It is kept as an explicit alternative until matched physical and
  * complete-SPERR evidence determine whether its extra parallel logic is
  * Pareto-useful.
  */
class Binary64ToSignedInt64RnePipelined extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary64ToSignedInt64RneRequest))
    val out = Decoupled(new Binary64ToSignedInt64RneResult)
  })

  private val requestValidReg = RegInit(false.B)
  private val requestReg = Reg(new Binary64ToSignedInt64RneRequest)
  private val alignedValidReg = RegInit(false.B)
  private val alignedSignReg = Reg(Bool())
  private val alignedMagnitudeReg = Reg(UInt(64.W))
  private val alignedGuardReg = Reg(Bool())
  private val alignedStickyReg = Reg(Bool())
  private val alignedAcceptedReg = Reg(Bool())
  private val alignedInexactReg = Reg(Bool())
  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new Binary64ToSignedInt64RneResult)
  private val resultAdvance = !resultValidReg || io.out.ready
  private val alignedAdvance = !alignedValidReg || resultAdvance
  private val requestAdvance = !requestValidReg || alignedAdvance

  io.in.ready := requestAdvance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(resultAdvance) {
    resultValidReg := alignedValidReg
    when(alignedValidReg) {
      val roundUp = alignedGuardReg &&
        (alignedStickyReg || alignedMagnitudeReg(0))
      val roundedMagnitude = alignedMagnitudeReg + roundUp
      val negativeBits = (~roundedMagnitude).asUInt + 1.U(64.W)
      resultReg.valueBits := Mux(
        alignedAcceptedReg,
        Mux(alignedSignReg, negativeBits, roundedMagnitude),
        0.U)
      resultReg.isValid := alignedAcceptedReg
      resultReg.inexact := alignedAcceptedReg &&
        (alignedInexactReg || alignedGuardReg || alignedStickyReg)
    }
  }

  when(alignedAdvance) {
    alignedValidReg := requestValidReg
    when(requestValidReg) {
      val raw = requestReg.storedBits
      val sign = raw(63)
      val exponent = raw(62, 52)
      val fraction = raw(51, 0)
      val significand = Cat(1.U(1.W), fraction)
      val rightAmount = 1075.U(11.W) - exponent
      val rightMagnitude = significand >> rightAmount
      val discardedAligned = (significand << (53.U - rightAmount))(52, 0)
      val leftMagnitude = significand << (exponent - 1075.U)

      alignedSignReg := sign
      alignedMagnitudeReg := 0.U
      alignedGuardReg := false.B
      alignedStickyReg := false.B
      alignedAcceptedReg := false.B
      alignedInexactReg := false.B

      when(exponent === 0.U) {
        // Signed zero is exact; every nonzero subnormal rounds to zero.
        alignedAcceptedReg := true.B
        alignedInexactReg := fraction.orR
      }.elsewhen(exponent < 1022.U) {
        // Every finite normal value in this range has magnitude below 0.5.
        alignedAcceptedReg := true.B
        alignedInexactReg := true.B
      }.elsewhen(exponent === 1022.U) {
        // Exact 0.5 ties to even zero; any larger magnitude rounds to one.
        alignedMagnitudeReg := 0.U
        alignedGuardReg := true.B
        alignedStickyReg := fraction.orR
        alignedAcceptedReg := true.B
      }.elsewhen(exponent > 1086.U) {
        // NaN, infinity and every larger finite magnitude are rejected.
        alignedAcceptedReg := false.B
      }.elsewhen(exponent === 1086.U) {
        // At unbiased exponent 63, only exactly -2^63 is representable.
        alignedMagnitudeReg := (BigInt(1) << 63).U
        alignedAcceptedReg := sign && !fraction.orR
      }.elsewhen(exponent >= 1075.U) {
        // Integral values with unbiased exponent 52 through 62.
        alignedMagnitudeReg := leftMagnitude(63, 0)
        alignedAcceptedReg := true.B
      }.otherwise {
        // Unbiased exponents 0 through 51 require nearest-even rounding.
        alignedMagnitudeReg := rightMagnitude
        alignedGuardReg := discardedAligned(52)
        alignedStickyReg := discardedAligned(51, 0).orR
        alignedAcceptedReg := true.B
      }
    }
  }

  when(requestAdvance) {
    requestValidReg := io.in.valid
    when(io.in.valid) {
      requestReg := io.in.bits
    }
  }
}

/** Internal composition wrapper for matched baseline/candidate studies. */
class Binary64ToSignedInt64RneSelected(val pipelined: Boolean) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary64ToSignedInt64RneRequest))
    val out = Decoupled(new Binary64ToSignedInt64RneResult)
  })

  if (pipelined) {
    val implementation = Module(new Binary64ToSignedInt64RnePipelined)
    implementation.io.in <> io.in
    io.out <> implementation.io.out
  } else {
    val implementation = Module(new Binary64ToSignedInt64Rne)
    implementation.io.in <> io.in
    io.out <> implementation.io.out
  }
}

/** One unsigned-int64 operand for binary64 nearest-even conversion. */
final class UnsignedInt64ToBinary64RneRequest extends Bundle {
  val value = UInt(64.W)
}

/** Binary64 result and standard IEEE conversion flags. */
final class UnsignedInt64ToBinary64RneResult extends Bundle {
  val storedBits = UInt(64.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Reusable unsigned-int64 to IEEE-binary64 nearest-ties-even conversion.
  *
  * Integers through 2^53 are exact; larger values are rounded according to the
  * binary64 format and report the ordinary HardFloat inexact flag. A one-entry
  * elastic register decouples the combinational conversion from consumers.
  */
class UnsignedInt64ToBinary64Rne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new UnsignedInt64ToBinary64RneRequest))
    val out = Decoupled(new UnsignedInt64ToBinary64RneResult)
  })

  private val convert = Module(new INToRecFN(64, 11, 53))
  convert.io.signedIn := false.B
  convert.io.in := io.in.bits.value
  convert.io.roundingMode := round_near_even
  convert.io.detectTininess := tininess_afterRounding

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new UnsignedInt64ToBinary64RneResult)
  private val advance = !resultValidReg || io.out.ready

  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(advance) {
    resultValidReg := io.in.valid
    when(io.in.valid) {
      resultReg.storedBits := fNFromRecFN(11, 53, convert.io.out)
      resultReg.exceptionFlags := convert.io.exceptionFlags
    }
  }
}

object EmitBinary64ToSignedInt64Rne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary64ToSignedInt64Rne,
    Array("--target-dir", "build/binary64_to_signed_int64_rne")
  )
}

object EmitBinary64ToSignedInt64RnePipelined extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary64ToSignedInt64RnePipelined,
    Array("--target-dir", "build/binary64_to_signed_int64_rne_pipelined")
  )
}

object EmitUnsignedInt64ToBinary64Rne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new UnsignedInt64ToBinary64Rne,
    Array("--target-dir", "build/unsigned_int64_to_binary64_rne")
  )
}
