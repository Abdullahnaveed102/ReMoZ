/*
 * ReMoZ | sperr | SperrBinary64OutlierCorrector256
 *
 * - Inputs: cfg (SperrBinary64OutlierConfig), in (SperrBinary64OutlierCorrectionRequest).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.adapters.UnsignedInt64ToBinary64Rne
import modularhwcomp.protocol.{SampleBeat, StreamStatus}
import modularhwcomp.quantization.{
  Binary64AddSubRneIterative,
  Binary64MulRne
}

/** One pre-correction binary64 value and decoded uint8 outlier position. */
final class SperrBinary64OutlierCorrectionRequest extends Bundle {
  val reconstructedBits = UInt(64.W)
  val magnitude = UInt(8.W)
  val nonnegative = Bool()
  val exceptionFlags = UInt(5.W)
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * Exact SPERR v0.8.5 inverse PWE outlier correction for 256 positions.
  *
  * A zero correction passes the pre-correction binary64 value unchanged.
  * Magnitude one uses upstream's special `1.1*PWE`; larger magnitudes use
  * `(magnitude-0.25)*PWE`.  The decoded sign is applied before one separately
  * rounded binary64 addition to the reconstruction.  This module intentionally
  * stops before inverse conditioning (mean restoration and FP32 narrowing).
  */
class SperrBinary64OutlierCorrector256 extends Module {
  private object State extends ChiselEnum {
    val Unconfigured, Ready, LaunchConvert, WaitConvert,
        LaunchQuarterSubtract, WaitQuarterSubtract, LaunchMultiply,
        WaitMultiply, LaunchAdd, WaitAdd, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SperrBinary64OutlierConfig))
    val in = Flipped(Decoupled(new SperrBinary64OutlierCorrectionRequest))
    val out = Decoupled(new SampleBeat(1, 64))
    val error = Valid(StreamStatus())
  })

  private val convert = Module(new UnsignedInt64ToBinary64Rne)
  private val arithmetic = Module(new Binary64AddSubRneIterative)
  private val multiply = Module(new Binary64MulRne)
  private val stateReg = RegInit(Unconfigured)
  private val pweReg = Reg(UInt(64.W))
  private val requestReg = Reg(new SperrBinary64OutlierCorrectionRequest)
  private val magnitudeBitsReg = Reg(UInt(64.W))
  private val correctionBitsReg = Reg(UInt(64.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val indexReg = RegInit(0.U(8.W))
  private val resultReg = Reg(new SampleBeat(1, 64))

  private def finite(bits: UInt): Bool = bits(62, 52) =/= "h7ff".U
  private def positiveFiniteNonzero(bits: UInt): Bool =
    !bits(63) && finite(bits) && bits(62, 0).orR

  io.cfg.ready := stateReg === Unconfigured
  io.in.ready := stateReg === Ready
  io.out.valid := stateReg === Result
  io.out.bits := resultReg
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  convert.io.in.valid := stateReg === LaunchConvert
  convert.io.in.bits.value := requestReg.magnitude
  convert.io.out.ready := stateReg === WaitConvert

  arithmetic.io.in.valid :=
    stateReg === LaunchQuarterSubtract || stateReg === LaunchAdd
  arithmetic.io.in.bits.lhsBits := Mux(
    stateReg === LaunchQuarterSubtract,
    magnitudeBitsReg,
    requestReg.reconstructedBits)
  arithmetic.io.in.bits.rhsBits := Mux(
    stateReg === LaunchQuarterSubtract,
    "h3fd0000000000000".U,
    correctionBitsReg)
  arithmetic.io.in.bits.subtract := stateReg === LaunchQuarterSubtract
  arithmetic.io.out.ready :=
    stateReg === WaitQuarterSubtract || stateReg === WaitAdd

  multiply.io.in.valid := stateReg === LaunchMultiply
  multiply.io.in.bits.lhsBits := pweReg
  multiply.io.in.bits.rhsBits := Mux(
    requestReg.magnitude === 1.U,
    "h3ff199999999999a".U,
    magnitudeBitsReg)
  multiply.io.out.ready := stateReg === WaitMultiply

  private def abort(status: StreamStatus.Type): Unit = {
    io.error.valid := true.B
    io.error.bits := status
    flagsReg := 0.U
    indexReg := 0.U
    stateReg := Unconfigured
  }

  private def publish(bits: UInt): Unit = {
    resultReg.samples(0) := bits
    resultReg.nSamples := 1.U
    resultReg.frameStart := requestReg.frameStart
    resultReg.frameEnd := requestReg.frameEnd
    stateReg := Result
  }

  when(io.cfg.fire) {
    when(positiveFiniteNonzero(io.cfg.bits.pweBits)) {
      pweReg := io.cfg.bits.pweBits
      flagsReg := 0.U
      indexReg := 0.U
      stateReg := Ready
    }.otherwise {
      abort(StreamStatus.UnsupportedConfig)
    }
  }
  when(io.in.fire) {
    val markerValid = io.in.bits.frameStart === (indexReg === 0.U) &&
      io.in.bits.frameEnd === (indexReg === 255.U)
    val canonicalZero = io.in.bits.magnitude.orR || io.in.bits.nonnegative
    when(!markerValid || !canonicalZero ||
        !finite(io.in.bits.reconstructedBits)) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      requestReg := io.in.bits
      flagsReg := io.in.bits.exceptionFlags
      when(io.in.bits.magnitude === 0.U) {
        resultReg.samples(0) := io.in.bits.reconstructedBits
        resultReg.nSamples := 1.U
        resultReg.frameStart := io.in.bits.frameStart
        resultReg.frameEnd := io.in.bits.frameEnd
        stateReg := Result
      }.elsewhen(io.in.bits.magnitude === 1.U) {
        stateReg := LaunchMultiply
      }.otherwise {
        stateReg := LaunchConvert
      }
    }
  }

  when(stateReg === LaunchConvert && convert.io.in.fire) {
    stateReg := WaitConvert
  }
  when(stateReg === WaitConvert && convert.io.out.fire) {
    magnitudeBitsReg := convert.io.out.bits.storedBits
    flagsReg := flagsReg | convert.io.out.bits.exceptionFlags
    stateReg := LaunchQuarterSubtract
  }
  when(stateReg === LaunchQuarterSubtract && arithmetic.io.in.fire) {
    stateReg := WaitQuarterSubtract
  }
  when(stateReg === WaitQuarterSubtract && arithmetic.io.out.fire) {
    when(!finite(arithmetic.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      magnitudeBitsReg := arithmetic.io.out.bits.storedBits
      flagsReg := flagsReg | arithmetic.io.out.bits.exceptionFlags
      stateReg := LaunchMultiply
    }
  }
  when(stateReg === LaunchMultiply && multiply.io.in.fire) {
    stateReg := WaitMultiply
  }
  when(stateReg === WaitMultiply && multiply.io.out.fire) {
    when(!finite(multiply.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      val correction = multiply.io.out.bits.storedBits
      correctionBitsReg := Cat(
        correction(63) ^ !requestReg.nonnegative,
        correction(62, 0))
      flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
      stateReg := LaunchAdd
    }
  }
  when(stateReg === LaunchAdd && arithmetic.io.in.fire) {
    stateReg := WaitAdd
  }
  when(stateReg === WaitAdd && arithmetic.io.out.fire) {
    when(!finite(arithmetic.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      flagsReg := flagsReg | arithmetic.io.out.bits.exceptionFlags
      publish(arithmetic.io.out.bits.storedBits)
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

object EmitSperrBinary64OutlierCorrector256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrBinary64OutlierCorrector256,
    Array("--target-dir", "build/sperr_binary64_outlier_corrector256"))
}
