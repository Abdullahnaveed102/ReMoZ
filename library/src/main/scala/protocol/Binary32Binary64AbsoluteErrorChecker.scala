/*
 * ReMoZ | protocol | Binary32Binary64AbsoluteErrorChecker
 *
 * - Input: in (Binary32Binary64AbsoluteErrorCheckRequest).
 * - Output: out (Binary32Binary64AbsoluteErrorCheckResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.{Cat, Decoupled}
import modularhwcomp.adapters.Binary32FiniteToBinary64
import modularhwcomp.protocol.StreamStatus

/** One FP32 reconstruction pair checked against a positive FP64 bound. */
final class Binary32Binary64AbsoluteErrorCheckRequest extends Bundle {
  val originalBits = UInt(32.W)
  val reconstructedBits = UInt(32.W)
  val errorBoundBits = UInt(64.W)
}

/** Exact outcome of the mixed-precision absolute-error predicate. */
final class Binary32Binary64AbsoluteErrorCheckResult extends Bundle {
  val withinBound = Bool()
  val exceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
}

/**
  * Reusable FP32 absolute-error checker with a binary64 error bound.
  *
  * The service evaluates the C/C++ predicate obtained by first subtracting two
  * binary32 values with nearest-even rounding, taking the exact absolute stored
  * value, widening it exactly to binary64, and comparing it to a positive finite
  * binary64 bound. HPEZ uses this mixed-precision rule after reconstruction, but
  * the primitive is independent of HPEZ indices and stream format.
  *
  * NaN/infinity operands and nonpositive or nonfinite bounds are rejected.
  * One request is active at a time and its result is retained under backpressure.
  */
class Binary32Binary64AbsoluteErrorChecker extends Module {
  private object State extends ChiselEnum {
    val Idle, LaunchDifference, WaitDifference, LaunchWiden, WaitWiden,
        Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new Binary32Binary64AbsoluteErrorCheckRequest))
    val out = Decoupled(new Binary32Binary64AbsoluteErrorCheckResult)
  })

  private val subtract = Module(new Binary32AddSubRneIterative)
  private val widen = Module(new Binary32FiniteToBinary64)

  private val stateReg = RegInit(Idle)
  private val requestReg =
    Reg(new Binary32Binary64AbsoluteErrorCheckRequest)
  private val differenceReg = Reg(UInt(32.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val resultReg =
    Reg(new Binary32Binary64AbsoluteErrorCheckResult)

  subtract.io.in.valid := false.B
  subtract.io.in.bits.lhsBits := 0.U
  subtract.io.in.bits.rhsBits := 0.U
  subtract.io.in.bits.subtract := true.B
  subtract.io.out.ready := false.B
  widen.io.in.valid := false.B
  widen.io.in.bits.storedBits := 0.U
  widen.io.out.ready := false.B

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private def finite32(bits: UInt): Bool = bits(30, 23) =/= 255.U
  private def positiveFinite64(bits: UInt): Bool =
    !bits(63) && bits(62, 52) =/= 2047.U && bits(62, 0).orR

  when(io.in.fire) {
    requestReg := io.in.bits
    flagsReg := 0.U
    when(finite32(io.in.bits.originalBits) &&
        finite32(io.in.bits.reconstructedBits) &&
        positiveFinite64(io.in.bits.errorBoundBits)) {
      stateReg := LaunchDifference
    }.otherwise {
      resultReg.withinBound := false.B
      resultReg.exceptionFlags := 0.U
      resultReg.isValid := false.B
      resultReg.status := Mux(
        positiveFinite64(io.in.bits.errorBoundBits),
        StreamStatus.MalformedStream, StreamStatus.UnsupportedConfig)
      stateReg := Result
    }
  }

  when(stateReg === LaunchDifference) {
    subtract.io.in.valid := true.B
    subtract.io.in.bits.lhsBits := requestReg.reconstructedBits
    subtract.io.in.bits.rhsBits := requestReg.originalBits
    when(subtract.io.in.fire) {
      stateReg := WaitDifference
    }
  }

  when(stateReg === WaitDifference) {
    subtract.io.out.ready := true.B
    when(subtract.io.out.fire) {
      differenceReg := subtract.io.out.bits.storedBits
      flagsReg := subtract.io.out.bits.exceptionFlags
      when(finite32(subtract.io.out.bits.storedBits)) {
        stateReg := LaunchWiden
      }.otherwise {
        resultReg.withinBound := false.B
        resultReg.exceptionFlags := subtract.io.out.bits.exceptionFlags
        resultReg.isValid := false.B
        resultReg.status := StreamStatus.ArithmeticOverflow
        stateReg := Result
      }
    }
  }

  when(stateReg === LaunchWiden) {
    widen.io.in.valid := true.B
    widen.io.in.bits.storedBits :=
      Cat(0.U(1.W), differenceReg(30, 0))
    when(widen.io.in.fire) {
      stateReg := WaitWiden
    }
  }

  when(stateReg === WaitWiden) {
    widen.io.out.ready := true.B
    when(widen.io.out.fire) {
      val pass = widen.io.out.bits.isValid &&
        widen.io.out.bits.storedBits <= requestReg.errorBoundBits
      resultReg.withinBound := pass
      resultReg.exceptionFlags :=
        flagsReg | widen.io.out.bits.exceptionFlags
      resultReg.isValid := widen.io.out.bits.isValid
      resultReg.status := Mux(
        !widen.io.out.bits.isValid, StreamStatus.InternalError,
        Mux(pass, StreamStatus.Success, StreamStatus.ErrorBoundViolation))
      stateReg := Result
    }
  }

  when(io.out.fire) {
    stateReg := Idle
  }
}

object EmitBinary32Binary64AbsoluteErrorChecker extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32Binary64AbsoluteErrorChecker,
    Array("--target-dir",
      "build/binary32_binary64_absolute_error_checker"))
}
