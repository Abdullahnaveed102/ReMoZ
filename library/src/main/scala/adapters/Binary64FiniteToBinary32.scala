/*
 * ReMoZ | adapters | Binary64FiniteToBinary32Rne
 *
 * - Input: in (Binary64FiniteToBinary32Request).
 * - Output: out (Binary64FiniteToBinary32Result).
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.{Cat, Decoupled}

/** Raw binary64 request for a checked IEEE binary32 narrowing operation. */
final class Binary64FiniteToBinary32Request extends Bundle {
  val storedBits = UInt(64.W)
}

/** Correctly rounded binary32 result with explicit domain status. */
final class Binary64FiniteToBinary32Result extends Bundle {
  val storedBits = UInt(32.W)
  val isValid = Bool()
  val exceptionFlags = UInt(5.W)
}

/**
  * Reusable finite binary64-to-binary32 adapter with nearest-even rounding.
  *
  * Finite normals, subnormals, and signed zeros are accepted. NaN, infinity,
  * and finite values whose rounded binary32 result overflows to infinity are
  * rejected explicitly. The elastic result register holds every field stable
  * under backpressure; no codec-family framing policy is embedded here.
  */
class Binary64FiniteToBinary32Rne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary64FiniteToBinary32Request))
    val out = Decoupled(new Binary64FiniteToBinary32Result)
  })

  private object State extends ChiselEnum {
    val Idle, ShiftSubnormal, Output = Value
  }
  import State._

  private val stateReg = RegInit(Idle)
  private val resultReg = Reg(new Binary64FiniteToBinary32Result)
  private val signReg = RegInit(false.B)
  private val workReg = RegInit(0.U(53.W))
  private val shiftRemainingReg = RegInit(0.U(6.W))
  private val stickyReg = RegInit(false.B)

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Output
  io.out.bits := resultReg

  private def finish(stored: UInt, valid: Bool, flags: UInt): Unit = {
    resultReg.storedBits := stored
    resultReg.isValid := valid
    resultReg.exceptionFlags := flags
    stateReg := Output
  }

  private def reject(flags: UInt = 0.U(5.W)): Unit = {
    finish(0.U(32.W), false.B, flags)
  }

  when(stateReg === Idle && io.in.fire) {
    val raw = io.in.bits.storedBits
    val sign = raw(63)
    val exponent = raw(62, 52)
    val fraction = raw(51, 0)
    val significand = Cat(1.U(1.W), fraction)

    when(exponent === 0.U) {
      val inexact = fraction.orR
      finish(Cat(sign, 0.U(31.W)), true.B,
        Cat(0.U(3.W), inexact, inexact))
    }.elsewhen(exponent === 2047.U) {
      reject()
    }.elsewhen(exponent < 873.U) {
      finish(Cat(sign, 0.U(31.W)), true.B, "b00011".U)
    }.elsewhen(exponent <= 896.U) {
      val shift = 926.U(11.W) - exponent
      signReg := sign
      workReg := significand
      shiftRemainingReg := shift(5, 0)
      stickyReg := false.B
      stateReg := ShiftSubnormal
    }.elsewhen(exponent <= 1150.U) {
      val retained = significand(52, 29)
      val discarded = significand(28, 0)
      val roundUp = significand(28) &&
        (significand(27, 0).orR || retained(0))
      val rounded = Cat(0.U(1.W), retained) + roundUp
      val nextExponent = exponent - 896.U + rounded(24)
      val overflow = nextExponent >= 255.U
      val narrowed = Cat(sign, nextExponent(7, 0),
        Mux(rounded(24), 0.U(23.W), rounded(22, 0)))
      finish(Mux(overflow, 0.U, narrowed), !overflow,
        Mux(overflow, "b00101".U,
          Cat(0.U(4.W), discarded.orR)))
    }.otherwise {
      reject("b00101".U)
    }
  }

  when(stateReg === ShiftSubnormal) {
    val shifted = Cat(0.U(1.W), workReg(52, 1))
    when(shiftRemainingReg === 1.U) {
      val guard = workReg(0)
      val inexact = guard || stickyReg
      val roundUp = guard && (stickyReg || shifted(0))
      val rounded = Cat(0.U(1.W), shifted) + roundUp
      val becomesNormal = rounded(23)
      val exponent = Mux(becomesNormal, 1.U(8.W), 0.U(8.W))
      val narrowed = Cat(signReg, exponent,
        Mux(becomesNormal, 0.U(23.W), rounded(22, 0)))
      val underflow = inexact && !becomesNormal
      finish(narrowed, true.B,
        Cat(0.U(3.W), underflow, inexact))
    }.otherwise {
      stickyReg := stickyReg || workReg(0)
      workReg := shifted
      shiftRemainingReg := shiftRemainingReg - 1.U
    }
  }

  when(stateReg === Output && io.out.fire) {
    stateReg := Idle
  }
}

object EmitBinary64FiniteToBinary32Rne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary64FiniteToBinary32Rne,
    Array("--target-dir", "build/binary64_finite_to_binary32_rne"))
}
