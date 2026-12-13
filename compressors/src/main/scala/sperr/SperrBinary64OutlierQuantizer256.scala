/*
 * ReMoZ | sperr | SperrBinary64OutlierQuantizer256
 *
 * - Inputs: cfg (SperrBinary64OutlierConfig), in (SperrBinary64OutlierCandidate).
 * - Outputs: out (SperrQuantizedCoefficient), error (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.adapters.Binary64ToSignedInt64RneSelected
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.quantization.{
  Binary64AddSubRneIterative,
  Binary64DivRne,
  Binary64MulRne
}

/** One runtime maximum-pointwise-error command for SPERR outlier coding. */
final class SperrBinary64OutlierConfig extends Bundle {
  val pweBits = UInt(64.W)
}

/** Original and pre-correction reconstruction at one conditioned position. */
final class SperrBinary64OutlierCandidate extends Bundle {
  val originalBits = UInt(64.W)
  val reconstructedBits = UInt(64.W)
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * Exact SPERR v0.8.5 PWE outlier detector and uint8 quantizer for 256 samples.
  *
  * Each candidate follows the upstream operation order: one frame-scoped
  * reciprocal `RNE(1/PWE)`, `diff=RNE(original-reconstructed)`, strict
  * `abs(diff)>PWE` selection, `RNE(diff*reciprocal)`, and nearest-even llrint.
  * Non-outliers become canonical positive zero positions for the downstream
  * 1D SPECK core.  The selected bounded profile rejects corrections whose
  * integer magnitude exceeds uint8 rather than silently changing its format.
  */
class SperrBinary64OutlierQuantizer256(
    val usePipelinedRneConversion: Boolean = false) extends Module {
  private object State extends ChiselEnum {
    val Unconfigured, LaunchReciprocal, WaitReciprocal, Ready,
        LaunchSubtract, WaitSubtract, CheckDifference, LaunchMultiply,
        WaitMultiply, LaunchConvert, WaitConvert, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SperrBinary64OutlierConfig))
    val in = Flipped(Decoupled(new SperrBinary64OutlierCandidate))
    val out = Decoupled(new SperrQuantizedCoefficient)
    val error = Valid(StreamStatus())
  })

  private val reciprocal = Module(new Binary64DivRne)
  private val subtract = Module(new Binary64AddSubRneIterative)
  private val multiply = Module(new Binary64MulRne)
  private val convert = Module(new Binary64ToSignedInt64RneSelected(
    usePipelinedRneConversion))
  private val stateReg = RegInit(Unconfigured)
  private val pweReg = Reg(UInt(64.W))
  private val reciprocalReg = Reg(UInt(64.W))
  private val requestReg = Reg(new SperrBinary64OutlierCandidate)
  private val differenceReg = Reg(UInt(64.W))
  private val scaledReg = Reg(UInt(64.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val indexReg = RegInit(0.U(8.W))
  private val resultReg = Reg(new SperrQuantizedCoefficient)

  private def finite(bits: UInt): Bool = bits(62, 52) =/= "h7ff".U
  private def positiveFiniteNonzero(bits: UInt): Bool =
    !bits(63) && finite(bits) && bits(62, 0).orR

  io.cfg.ready := stateReg === Unconfigured
  io.in.ready := stateReg === Ready
  io.out.valid := stateReg === Result
  io.out.bits := resultReg
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  reciprocal.io.in.valid := stateReg === LaunchReciprocal
  reciprocal.io.in.bits.numeratorBits := "h3ff0000000000000".U
  reciprocal.io.in.bits.denominatorBits := pweReg
  reciprocal.io.out.ready := stateReg === WaitReciprocal
  subtract.io.in.valid := stateReg === LaunchSubtract
  subtract.io.in.bits.lhsBits := requestReg.originalBits
  subtract.io.in.bits.rhsBits := requestReg.reconstructedBits
  subtract.io.in.bits.subtract := true.B
  subtract.io.out.ready := stateReg === WaitSubtract
  multiply.io.in.valid := stateReg === LaunchMultiply
  multiply.io.in.bits.lhsBits := differenceReg
  multiply.io.in.bits.rhsBits := reciprocalReg
  multiply.io.out.ready := stateReg === WaitMultiply
  convert.io.in.valid := stateReg === LaunchConvert
  convert.io.in.bits.storedBits := scaledReg
  convert.io.out.ready := stateReg === WaitConvert

  private def abort(status: StreamStatus.Type): Unit = {
    io.error.valid := true.B
    io.error.bits := status
    flagsReg := 0.U
    indexReg := 0.U
    stateReg := Unconfigured
  }

  when(io.cfg.fire) {
    when(positiveFiniteNonzero(io.cfg.bits.pweBits)) {
      pweReg := io.cfg.bits.pweBits
      flagsReg := 0.U
      indexReg := 0.U
      stateReg := LaunchReciprocal
    }.otherwise {
      abort(StreamStatus.UnsupportedConfig)
    }
  }
  when(stateReg === LaunchReciprocal && reciprocal.io.in.fire) {
    stateReg := WaitReciprocal
  }
  when(stateReg === WaitReciprocal && reciprocal.io.out.fire) {
    when(!finite(reciprocal.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      reciprocalReg := reciprocal.io.out.bits.storedBits
      flagsReg := reciprocal.io.out.bits.exceptionFlags
      stateReg := Ready
    }
  }

  when(io.in.fire) {
    val markerValid = io.in.bits.frameStart === (indexReg === 0.U) &&
      io.in.bits.frameEnd === (indexReg === 255.U)
    val numericValid = finite(io.in.bits.originalBits) &&
      finite(io.in.bits.reconstructedBits)
    when(!markerValid || !numericValid) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      requestReg := io.in.bits
      stateReg := LaunchSubtract
    }
  }
  when(stateReg === LaunchSubtract && subtract.io.in.fire) {
    stateReg := WaitSubtract
  }
  when(stateReg === WaitSubtract && subtract.io.out.fire) {
    when(!finite(subtract.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      differenceReg := subtract.io.out.bits.storedBits
      flagsReg := flagsReg | subtract.io.out.bits.exceptionFlags
      stateReg := CheckDifference
    }
  }
  when(stateReg === CheckDifference) {
    val magnitudeBits = Cat(0.U(1.W), differenceReg(62, 0))
    when(magnitudeBits > pweReg) {
      stateReg := LaunchMultiply
    }.otherwise {
      resultReg.magnitude := 0.U
      resultReg.nonnegative := true.B
      resultReg.exceptionFlags := flagsReg
      resultReg.frameStart := requestReg.frameStart
      resultReg.frameEnd := requestReg.frameEnd
      stateReg := Result
    }
  }
  when(stateReg === LaunchMultiply && multiply.io.in.fire) {
    stateReg := WaitMultiply
  }
  when(stateReg === WaitMultiply && multiply.io.out.fire) {
    when(!finite(multiply.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      scaledReg := multiply.io.out.bits.storedBits
      flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
      stateReg := LaunchConvert
    }
  }
  when(stateReg === LaunchConvert && convert.io.in.fire) {
    stateReg := WaitConvert
  }
  when(stateReg === WaitConvert && convert.io.out.fire) {
    val signedBits = convert.io.out.bits.valueBits
    val negative = signedBits(63)
    val magnitude = Mux(negative,
      (~signedBits).asUInt +% 1.U(64.W), signedBits)
    when(!convert.io.out.bits.isValid || magnitude > 255.U) {
      abort(StreamStatus.UnsupportedConfig)
    }.otherwise {
      resultReg.magnitude := magnitude
      resultReg.nonnegative := !negative
      resultReg.exceptionFlags := flagsReg |
        Mux(convert.io.out.bits.inexact, 1.U(5.W), 0.U(5.W))
      resultReg.frameStart := requestReg.frameStart
      resultReg.frameEnd := requestReg.frameEnd
      stateReg := Result
    }
  }

  when(io.out.fire) {
    flagsReg := 0.U
    when(resultReg.frameEnd) {
      indexReg := 0.U
      stateReg := Unconfigured
    }.otherwise {
      indexReg := indexReg + 1.U
      stateReg := Ready
    }
  }
}

object EmitSperrBinary64OutlierQuantizer256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrBinary64OutlierQuantizer256,
    Array("--target-dir", "build/sperr_binary64_outlier_quantizer256"))
}
