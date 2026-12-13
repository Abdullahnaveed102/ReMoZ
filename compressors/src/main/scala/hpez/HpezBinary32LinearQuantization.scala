/*
 * ReMoZ | hpez | HpezBinary32LinearQuantization
 *
 * - Inputs: cfg (HpezBinary32QuantizerConfig), in (HpezBinary32PredictionResult).
 * - Outputs: cfgError (StreamStatus), out (HpezBinary32QuantizedSample).
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  Binary32FiniteToBinary64,
  Binary64ToSignedInt32TowardZero
}
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.quantization.{
  Binary32AddSubRneIterative,
  Binary32Binary64AbsoluteErrorChecker,
  Binary32SignedCoefficientScaleAddRne,
  Binary64DivRne,
  Binary64MulRne
}

/** One runtime HPEZ level configuration. The error bound is upstream binary64. */
final class HpezBinary32QuantizerConfig extends Bundle {
  val frameId = UInt(16.W)
  val level = UInt(3.W)
  val errorBoundBits = UInt(64.W)
}

/** One HPEZ quantized value plus its exact reconstructed dependency. */
final class HpezBinary32QuantizedSample extends Bundle {
  val quantIndex = UInt(16.W)
  val reconstructedBits = UInt(32.W)
  val unpredictable = Bool()
  val unpredictableBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * Reference-aligned QoZ/HPEZ binary32 linear quantizer.
  *
  * This family wrapper preserves upstream QoZ 2.0's mixed-precision operation
  * order: diff is rounded as binary32; abs(diff) is widened exactly and
  * multiplied by the binary64 reciprocal bound; the product is truncated to
  * signed int32; and reconstruction performs binary64 coefficient*bound plus
  * binary64(prediction), followed by one binary32 narrowing. The final error
  * predicate subtracts in binary32 and compares the exactly widened magnitude
  * to the binary64 bound. Index radius is the upstream fixed value 32768.
  *
  * Only HPEZ index policy and level configuration live here. Floating-point
  * arithmetic, checked conversion, affine reconstruction, and proof checking
  * are reusable services with their own native contracts. A new configuration
  * may be accepted between samples so HPEZ can change its bound by level.
  */
class HpezBinary32LinearQuantizer extends Module {
  private object State extends ChiselEnum {
    val Idle, LaunchReciprocal, WaitReciprocal, LaunchDifference,
        WaitDifference, LaunchWiden, WaitWiden, LaunchScale, WaitScale,
        LaunchTruncate, WaitTruncate, LaunchReconstruct, WaitReconstruct,
        LaunchProof, WaitProof, PublishRaw, PublishInvalid, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new HpezBinary32QuantizerConfig))
    val cfgError = Valid(StreamStatus())
    val in = Flipped(Decoupled(new HpezBinary32PredictionResult))
    val out = Decoupled(new HpezBinary32QuantizedSample)
  })

  private val reciprocal = Module(new Binary64DivRne)
  private val difference = Module(new Binary32AddSubRneIterative)
  private val widen = Module(new Binary32FiniteToBinary64)
  private val scale = Module(new Binary64MulRne)
  private val truncate = Module(new Binary64ToSignedInt32TowardZero)
  private val reconstruct =
    Module(new Binary32SignedCoefficientScaleAddRne)
  private val proof = Module(new Binary32Binary64AbsoluteErrorChecker)

  private val stateReg = RegInit(Idle)
  private val configuredReg = RegInit(false.B)
  private val frameOpenReg = RegInit(false.B)
  private val frameIdReg = RegInit(0.U(16.W))
  private val levelReg = RegInit(0.U(3.W))
  private val errorBoundReg = RegInit(0.U(64.W))
  private val reciprocalReg = RegInit(0.U(64.W))
  private val requestReg = Reg(new HpezBinary32PredictionResult)
  private val differenceReg = Reg(UInt(32.W))
  private val productReg = Reg(UInt(64.W))
  private val coefficientReg = Reg(SInt(32.W))
  private val quantIndexReg = Reg(UInt(16.W))
  private val candidateReg = Reg(UInt(32.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val invalidStatusReg = RegInit(StreamStatus.ProtocolViolation)
  private val resultReg = Reg(new HpezBinary32QuantizedSample)

  reciprocal.io.in.valid := false.B
  reciprocal.io.in.bits.numeratorBits := "h3ff0000000000000".U
  reciprocal.io.in.bits.denominatorBits := errorBoundReg
  reciprocal.io.out.ready := false.B
  difference.io.in.valid := false.B
  difference.io.in.bits.lhsBits := 0.U
  difference.io.in.bits.rhsBits := 0.U
  difference.io.in.bits.subtract := true.B
  difference.io.out.ready := false.B
  widen.io.in.valid := false.B
  widen.io.in.bits.storedBits := 0.U
  widen.io.out.ready := false.B
  scale.io.in.valid := false.B
  scale.io.in.bits.lhsBits := 0.U
  scale.io.in.bits.rhsBits := 0.U
  scale.io.out.ready := false.B
  truncate.io.in.valid := false.B
  truncate.io.in.bits.storedBits := 0.U
  truncate.io.out.ready := false.B
  reconstruct.io.in.valid := false.B
  reconstruct.io.in.bits.predictionBits := 0.U
  reconstruct.io.in.bits.coefficient := 0.S
  reconstruct.io.in.bits.scaleBits := 0.U
  reconstruct.io.out.ready := false.B
  proof.io.in.valid := false.B
  proof.io.in.bits.originalBits := 0.U
  proof.io.in.bits.reconstructedBits := 0.U
  proof.io.in.bits.errorBoundBits := 0.U
  proof.io.out.ready := false.B

  io.cfg.ready := stateReg === Idle
  io.cfgError.valid := false.B
  io.cfgError.bits := StreamStatus.Success
  io.in.ready := stateReg === Idle && configuredReg && !io.cfg.valid
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private def finite32(bits: UInt): Bool = bits(30, 23) =/= 255.U
  private def positiveFinite64(bits: UInt): Bool =
    !bits(63) && bits(62, 52) =/= 2047.U && bits(62, 0).orR

  private def publishRaw(): Unit = {
    resultReg.quantIndex := 0.U
    resultReg.reconstructedBits := requestReg.originalBits
    resultReg.unpredictable := true.B
    resultReg.unpredictableBits := requestReg.originalBits
    resultReg.arithmeticExceptionFlags := flagsReg
    resultReg.isValid := true.B
    resultReg.status := StreamStatus.Success
    resultReg.frameStart := requestReg.frameStart
    resultReg.frameEnd := requestReg.frameEnd
    stateReg := Result
  }

  private def publishInvalid(): Unit = {
    resultReg.quantIndex := 0.U
    resultReg.reconstructedBits := 0.U
    resultReg.unpredictable := false.B
    resultReg.unpredictableBits := 0.U
    resultReg.arithmeticExceptionFlags := 0.U
    resultReg.isValid := false.B
    resultReg.status := invalidStatusReg
    resultReg.frameStart := false.B
    resultReg.frameEnd := false.B
    stateReg := Result
  }

  when(io.cfg.fire) {
    when(positiveFinite64(io.cfg.bits.errorBoundBits) &&
        io.cfg.bits.level >= 1.U && io.cfg.bits.level <= 4.U) {
      frameIdReg := io.cfg.bits.frameId
      levelReg := io.cfg.bits.level
      errorBoundReg := io.cfg.bits.errorBoundBits
      stateReg := LaunchReciprocal
    }.otherwise {
      configuredReg := false.B
      io.cfgError.valid := true.B
      io.cfgError.bits := StreamStatus.UnsupportedConfig
    }
  }

  when(stateReg === LaunchReciprocal) {
    reciprocal.io.in.valid := true.B
    when(reciprocal.io.in.fire) { stateReg := WaitReciprocal }
  }
  when(stateReg === WaitReciprocal) {
    reciprocal.io.out.ready := true.B
    when(reciprocal.io.out.fire) {
      reciprocalReg := reciprocal.io.out.bits.storedBits
      when(positiveFinite64(reciprocal.io.out.bits.storedBits)) {
        configuredReg := true.B
        stateReg := Idle
      }.otherwise {
        configuredReg := false.B
        io.cfgError.valid := true.B
        io.cfgError.bits := StreamStatus.UnsupportedConfig
        stateReg := Idle
      }
    }
  }

  when(io.in.fire) {
    requestReg := io.in.bits
    flagsReg := io.in.bits.arithmeticExceptionFlags
    val markersValid = io.in.bits.frameStart === !frameOpenReg
    val requestValid = io.in.bits.isValid &&
      io.in.bits.status === StreamStatus.Success
    when(!markersValid || !requestValid) {
      invalidStatusReg := Mux(
        !markersValid,
        StreamStatus.ProtocolViolation,
        Mux(io.in.bits.status =/= StreamStatus.Success,
          io.in.bits.status, StreamStatus.MalformedStream))
      configuredReg := false.B
      frameOpenReg := false.B
      stateReg := PublishInvalid
    }.otherwise {
      when(io.in.bits.frameEnd) {
        configuredReg := false.B
        frameOpenReg := false.B
      }.otherwise {
        frameOpenReg := true.B
      }
      when(!finite32(io.in.bits.originalBits) ||
          !finite32(io.in.bits.predictedBits)) {
        stateReg := PublishRaw
      }.otherwise {
        stateReg := LaunchDifference
      }
    }
  }

  when(stateReg === LaunchDifference) {
    difference.io.in.valid := true.B
    difference.io.in.bits.lhsBits := requestReg.originalBits
    difference.io.in.bits.rhsBits := requestReg.predictedBits
    when(difference.io.in.fire) { stateReg := WaitDifference }
  }
  when(stateReg === WaitDifference) {
    difference.io.out.ready := true.B
    when(difference.io.out.fire) {
      differenceReg := difference.io.out.bits.storedBits
      flagsReg := flagsReg | difference.io.out.bits.exceptionFlags
      stateReg := Mux(finite32(difference.io.out.bits.storedBits),
        LaunchWiden, PublishRaw)
    }
  }

  when(stateReg === LaunchWiden) {
    widen.io.in.valid := true.B
    widen.io.in.bits.storedBits :=
      Cat(0.U(1.W), differenceReg(30, 0))
    when(widen.io.in.fire) { stateReg := WaitWiden }
  }
  when(stateReg === WaitWiden) {
    widen.io.out.ready := true.B
    when(widen.io.out.fire) {
      productReg := widen.io.out.bits.storedBits
      flagsReg := flagsReg | widen.io.out.bits.exceptionFlags
      stateReg := Mux(widen.io.out.bits.isValid, LaunchScale, PublishRaw)
    }
  }

  when(stateReg === LaunchScale) {
    scale.io.in.valid := true.B
    scale.io.in.bits.lhsBits := productReg
    scale.io.in.bits.rhsBits := reciprocalReg
    when(scale.io.in.fire) { stateReg := WaitScale }
  }
  when(stateReg === WaitScale) {
    scale.io.out.ready := true.B
    when(scale.io.out.fire) {
      productReg := scale.io.out.bits.storedBits
      flagsReg := flagsReg | scale.io.out.bits.exceptionFlags
      stateReg := LaunchTruncate
    }
  }

  when(stateReg === LaunchTruncate) {
    truncate.io.in.valid := true.B
    truncate.io.in.bits.storedBits := productReg
    when(truncate.io.in.fire) { stateReg := WaitTruncate }
  }
  when(stateReg === WaitTruncate) {
    truncate.io.out.ready := true.B
    when(truncate.io.out.fire) {
      val rawIndex = truncate.io.out.bits.valueBits +& 1.U
      val inRange = truncate.io.out.bits.isValid &&
        !truncate.io.out.bits.valueBits(31) && rawIndex < 65536.U
      val halfIndex = rawIndex(15, 1)
      val differenceNegative = differenceReg(31) &&
        differenceReg(30, 0).orR
      val positiveCoefficient =
        Cat(0.U(16.W), halfIndex, 0.U(1.W)).asSInt
      when(inRange) {
        coefficientReg := Mux(
          differenceNegative, -positiveCoefficient, positiveCoefficient)
        quantIndexReg := Mux(
          differenceNegative,
          32768.U(17.W) - halfIndex,
          32768.U(17.W) + halfIndex)(15, 0)
        stateReg := LaunchReconstruct
      }.otherwise {
        stateReg := PublishRaw
      }
    }
  }

  when(stateReg === LaunchReconstruct) {
    reconstruct.io.in.valid := true.B
    reconstruct.io.in.bits.predictionBits := requestReg.predictedBits
    reconstruct.io.in.bits.coefficient := coefficientReg
    reconstruct.io.in.bits.scaleBits := errorBoundReg
    when(reconstruct.io.in.fire) { stateReg := WaitReconstruct }
  }
  when(stateReg === WaitReconstruct) {
    reconstruct.io.out.ready := true.B
    when(reconstruct.io.out.fire) {
      candidateReg := reconstruct.io.out.bits.reconstructedBits
      flagsReg := flagsReg | reconstruct.io.out.bits.exceptionFlags
      stateReg := Mux(reconstruct.io.out.bits.isValid,
        LaunchProof, PublishRaw)
    }
  }

  when(stateReg === LaunchProof) {
    proof.io.in.valid := true.B
    proof.io.in.bits.originalBits := requestReg.originalBits
    proof.io.in.bits.reconstructedBits := candidateReg
    proof.io.in.bits.errorBoundBits := errorBoundReg
    when(proof.io.in.fire) { stateReg := WaitProof }
  }
  when(stateReg === WaitProof) {
    proof.io.out.ready := true.B
    when(proof.io.out.fire) {
      flagsReg := flagsReg | proof.io.out.bits.exceptionFlags
      when(proof.io.out.bits.isValid && proof.io.out.bits.withinBound) {
        resultReg.quantIndex := quantIndexReg
        resultReg.reconstructedBits := candidateReg
        resultReg.unpredictable := false.B
        resultReg.unpredictableBits := 0.U
        resultReg.arithmeticExceptionFlags :=
          flagsReg | proof.io.out.bits.exceptionFlags
        resultReg.isValid := true.B
        resultReg.status := StreamStatus.Success
        resultReg.frameStart := requestReg.frameStart
        resultReg.frameEnd := requestReg.frameEnd
        stateReg := Result
      }.otherwise {
        stateReg := PublishRaw
      }
    }
  }

  when(stateReg === PublishRaw) { publishRaw() }
  when(stateReg === PublishInvalid) { publishInvalid() }
  when(io.out.fire) { stateReg := Idle }
}

object EmitHpezBinary32LinearQuantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezBinary32LinearQuantizer,
    Array("--target-dir", "build/hpez_binary32_linear_quantizer"))
}
