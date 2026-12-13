/*
 * ReMoZ | adapters | FloatingIntegerConversions
 *
 * Raw binary32 request for an exact finite widening operation.
 * - Definitions: Binary32FiniteToBinary64Request, Binary32FiniteToBinary64Result,
 *   Binary32FiniteToBinary64.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.{Cat, Decoupled, Enum}
import hardfloat.{
  INToRecFN, RecFNToRecFN, fNFromRecFN, recFNFromFN
}
import hardfloat.consts.{
  round_near_even, tininess_afterRounding
}

/** Raw binary32 request for an exact finite widening operation. */
final class Binary32FiniteToBinary64Request extends Bundle {
  val storedBits = UInt(32.W)
}

/** Checked exact binary64 representation of a finite binary32 value. */
final class Binary32FiniteToBinary64Result extends Bundle {
  val storedBits = UInt(64.W)
  val isValid = Bool()
  val exceptionFlags = UInt(5.W)
}

/**
  * Reusable exact widening adapter from finite IEEE binary32 to binary64.
  *
  * Normal values, subnormals, and signed zeros are represented exactly. NaNs
  * and infinities are rejected because numeric codec profiles must define
  * exceptional-value policy explicitly; rejected requests return canonical
  * zero with `isValid=false`. The result register is elastic under stalls.
  */
class Binary32FiniteToBinary64 extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32FiniteToBinary64Request))
    val out = Decoupled(new Binary32FiniteToBinary64Result)
  })

  private val convert = Module(new RecFNToRecFN(8, 24, 11, 53))
  convert.io.in := recFNFromFN(8, 24, io.in.bits.storedBits)
  convert.io.roundingMode := round_near_even
  convert.io.detectTininess := tininess_afterRounding

  private val finite = io.in.bits.storedBits(30, 23) =/= 255.U
  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new Binary32FiniteToBinary64Result)
  private val advance = !resultValidReg || io.out.ready

  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg
  when(advance) {
    resultValidReg := io.in.valid
    when(io.in.valid) {
      resultReg.storedBits := Mux(
        finite, fNFromRecFN(11, 53, convert.io.out), 0.U)
      resultReg.isValid := finite
      resultReg.exceptionFlags := Mux(
        finite, convert.io.exceptionFlags, 0.U)
    }
  }
}

/** Raw binary64 request for signed-int32 truncation toward zero. */
final class Binary64ToSignedInt32Request extends Bundle {
  val storedBits = UInt(64.W)
}

/** Checked two's-complement signed-int32 conversion result. */
final class Binary64ToSignedInt32Result extends Bundle {
  val valueBits = UInt(32.W)
  val isValid = Bool()
  val inexact = Bool()
}

/**
  * Reusable finite binary64 to signed-int32 conversion toward zero.
  *
  * This implements the defined portion of a C floating-to-integer cast. NaN,
  * infinity, and out-of-range values are rejected before their unspecified C
  * behavior can enter a codec. Accepted negative and positive fractional
  * values truncate toward zero and preserve the two's-complement result bits.
  * Fixed 1/2-, 4/8-, and 16/32-bit shift stages replace a monolithic converter
  * path. The bounded multi-cycle implementation preserves exact checked-cast
  * semantics and stable ready/valid behavior while improving timing margin.
  */
class Binary64ToSignedInt32TowardZero extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary64ToSignedInt32Request))
    val out = Decoupled(new Binary64ToSignedInt32Result)
  })

  private val idle :: shiftLow :: shiftMid :: shiftHigh :: pack :: result :: Nil = Enum(6)
  private val stateReg = RegInit(idle)
  private val signReg = Reg(Bool())
  private val shiftReg = Reg(UInt(6.W))
  private val significandReg = Reg(UInt(53.W))
  private val stickyReg = RegInit(false.B)
  private val resultReg = Reg(new Binary64ToSignedInt32Result)

  io.in.ready := stateReg === idle
  io.out.valid := stateReg === result
  io.out.bits := resultReg

  when(io.in.fire) {
    val bits = io.in.bits.storedBits
    val sign = bits(63)
    val exponent = bits(62, 52)
    val fraction = bits(51, 0)
    val nonzero = bits(62, 0).orR
    val belowOne = exponent <= 1022.U
    val normalInRange = exponent >= 1023.U && exponent <= 1053.U
    val minimumSignedRange =
      sign && exponent === 1054.U && fraction < "h200000".U

    when(belowOne) {
      resultReg.valueBits := 0.U
      resultReg.isValid := true.B
      resultReg.inexact := nonzero
      stateReg := result
    }.elsewhen(normalInRange) {
      signReg := sign
      shiftReg := (1075.U(11.W) - exponent)(5, 0)
      significandReg := Cat(1.B, fraction)
      stickyReg := false.B
      stateReg := shiftLow
    }.elsewhen(minimumSignedRange) {
      resultReg.valueBits := "h80000000".U
      resultReg.isValid := true.B
      resultReg.inexact := fraction.orR
      stateReg := result
    }.otherwise {
      resultReg.valueBits := 0.U
      resultReg.isValid := false.B
      resultReg.inexact := false.B
      stateReg := result
    }
  }

  when(stateReg === shiftLow) {
    val shiftedOne =
      Mux(shiftReg(0), significandReg >> 1, significandReg)
    val stickyOne =
      stickyReg || (shiftReg(0) && significandReg(0))
    significandReg :=
      Mux(shiftReg(1), shiftedOne >> 2, shiftedOne)
    stickyReg :=
      stickyOne || (shiftReg(1) && shiftedOne(1, 0).orR)
    stateReg := shiftMid
  }

  when(stateReg === shiftMid) {
    val shiftedFour =
      Mux(shiftReg(2), significandReg >> 4, significandReg)
    val stickyFour =
      stickyReg || (shiftReg(2) && significandReg(3, 0).orR)
    significandReg :=
      Mux(shiftReg(3), shiftedFour >> 8, shiftedFour)
    stickyReg :=
      stickyFour || (shiftReg(3) && shiftedFour(7, 0).orR)
    stateReg := shiftHigh
  }

  when(stateReg === shiftHigh) {
    val shiftedSixteen =
      Mux(shiftReg(4), significandReg >> 16, significandReg)
    val stickySixteen =
      stickyReg || (shiftReg(4) && significandReg(15, 0).orR)
    significandReg :=
      Mux(shiftReg(5), shiftedSixteen >> 32, shiftedSixteen)
    stickyReg :=
      stickySixteen || (shiftReg(5) && shiftedSixteen(31, 0).orR)
    stateReg := pack
  }

  when(stateReg === pack) {
    val magnitude = significandReg(31, 0)
    resultReg.valueBits :=
      Mux(signReg, (~magnitude).asUInt +% 1.U(32.W), magnitude)
    resultReg.isValid := true.B
    resultReg.inexact := stickyReg
    stateReg := result
  }

  when(stateReg === result && io.out.ready) {
    stateReg := idle
  }
}

/**
  * Exact single-stage alternative for finite binary64-to-signed-int32 casts.
  *
  * This module implements the same checked C truncation contract as
  * [[Binary64ToSignedInt32TowardZero]], but places the bounded 53-bit shift and
  * discarded-bit comparison before one elastic result register. It is an
  * architecture alternative for clients that value latency over the staged
  * implementation's routing margin; no codec should select it without matched
  * cycle and physical evidence.
  */
class Binary64ToSignedInt32TowardZeroSingleStage extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary64ToSignedInt32Request))
    val out = Decoupled(new Binary64ToSignedInt32Result)
  })

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new Binary64ToSignedInt32Result)
  private val advance = !resultValidReg || io.out.ready

  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(advance) {
    resultValidReg := io.in.valid
    when(io.in.valid) {
      val bits = io.in.bits.storedBits
      val sign = bits(63)
      val exponent = bits(62, 52)
      val fraction = bits(51, 0)
      val nonzero = bits(62, 0).orR
      val belowOne = exponent <= 1022.U
      val normalInRange = exponent >= 1023.U && exponent <= 1053.U
      val minimumSignedRange =
        sign && exponent === 1054.U && fraction < "h200000".U
      val significand = Cat(1.B, fraction)
      val shift = (1075.U(11.W) - exponent)(5, 0)
      val magnitude = (significand >> shift)(31, 0)
      val restored = (magnitude.pad(53) << shift)(52, 0)

      when(belowOne) {
        resultReg.valueBits := 0.U
        resultReg.isValid := true.B
        resultReg.inexact := nonzero
      }.elsewhen(normalInRange) {
        resultReg.valueBits :=
          Mux(sign, (~magnitude).asUInt +% 1.U(32.W), magnitude)
        resultReg.isValid := true.B
        resultReg.inexact := restored =/= significand
      }.elsewhen(minimumSignedRange) {
        resultReg.valueBits := "h80000000".U
        resultReg.isValid := true.B
        resultReg.inexact := fraction.orR
      }.otherwise {
        resultReg.valueBits := 0.U
        resultReg.isValid := false.B
        resultReg.inexact := false.B
      }
    }
  }
}

/** Raw signed-int32 request for nearest-even binary32 conversion. */
final class SignedInt32ToBinary32Request extends Bundle {
  val valueBits = UInt(32.W)
}

/** Binary32 representation and IEEE conversion flags. */
final class SignedInt32ToBinary32Result extends Bundle {
  val storedBits = UInt(32.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Reusable signed-int32 to IEEE-binary32 nearest-even conversion.
  *
  * Every signed-int32 value has a finite binary32 result, although large
  * magnitudes may be inexact. This is the explicit numeric conversion needed
  * before upstream SZp's binary32 reconstruction multiply.
  */
class SignedInt32ToBinary32Rne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SignedInt32ToBinary32Request))
    val out = Decoupled(new SignedInt32ToBinary32Result)
  })

  private val convert = Module(new INToRecFN(32, 8, 24))
  convert.io.signedIn := true.B
  convert.io.in := io.in.bits.valueBits
  convert.io.roundingMode := round_near_even
  convert.io.detectTininess := tininess_afterRounding

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new SignedInt32ToBinary32Result)
  private val advance = !resultValidReg || io.out.ready

  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg
  when(advance) {
    resultValidReg := io.in.valid
    when(io.in.valid) {
      resultReg.storedBits := fNFromRecFN(8, 24, convert.io.out)
      resultReg.exceptionFlags := convert.io.exceptionFlags
    }
  }
}

object EmitBinary32FiniteToBinary64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32FiniteToBinary64,
    Array("--target-dir", "build/binary32_finite_to_binary64")
  )
}

object EmitBinary64ToSignedInt32TowardZero extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary64ToSignedInt32TowardZero,
    Array("--target-dir", "build/binary64_to_signed_int32_toward_zero")
  )
}

object EmitBinary64ToSignedInt32TowardZeroSingleStage extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary64ToSignedInt32TowardZeroSingleStage,
    Array("--target-dir", "build/binary64_to_signed_int32_toward_zero_single_stage")
  )
}

object EmitSignedInt32ToBinary32Rne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SignedInt32ToBinary32Rne,
    Array("--target-dir", "build/signed_int32_to_binary32_rne")
  )
}
