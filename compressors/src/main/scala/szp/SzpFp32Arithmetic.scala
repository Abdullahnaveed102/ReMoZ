/*
 * ReMoZ | szp | SzpFp32Arithmetic
 *
 * Exact quantization arithmetic for the selected upstream SZp FP32 profile.
 * - Definitions: SzpFp32Quantizer, SzpFp32Dequantizer, EmitSzpFp32Quantizer.
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  Binary32FiniteToBinary64,
  Binary64ToSignedInt32TowardZero,
  Binary64ToSignedInt32TowardZeroSingleStage,
  SignedInt32ToBinary32Rne
}
import modularhwcomp.protocol._
import modularhwcomp.quantization.{
  Binary32DivRne,
  Binary32ExactAbsoluteErrorChecker,
  Binary32MulRne,
  Binary32MulRneIterative,
  Binary64MulRne
}

/**
  * Exact quantization arithmetic for the selected upstream SZp FP32 profile.
  *
  * Upstream casts the API bound to binary32 and rounds 1/E in binary32 before
  * widening that reciprocal exactly. Each finite binary32 sample is widened
  * exactly, multiplied in binary64, and converted to signed int32 toward zero.
  * Before publishing an index, this controller reproduces the inverse's
  * signed-int32-to-binary32 conversion and binary32 multiplication, then proves
  * the exact final absolute error is at most the stored bound. A violation
  * rejects the frame; no alternate index or raw escape changes the wire format.
  * Frame markers and numeric context are retained across all service latency.
  */
class SzpFp32Quantizer(
    val useSingleStageInt32Converter: Boolean = false,
    val usePipelinedReconstructionMultiplier: Boolean = false,
    val expediteExactNormalScale: Boolean = false) extends Module {
  require(!(usePipelinedReconstructionMultiplier && expediteExactNormalScale),
    "the exact-scale shortcut is an iterative multiplier alternative")
  private object State extends ChiselEnum {
    val Idle, LaunchDivide, WaitDivide, LaunchReciprocalWiden, WaitReciprocalWiden,
        AwaitSample, LaunchSampleWiden, WaitSampleWiden, LaunchMultiply,
        WaitMultiply, LaunchConvert, WaitConvert, LaunchReconstructConvert,
        WaitReconstructConvert, LaunchReconstructMultiply, WaitReconstructMultiply,
        LaunchProof, WaitProof, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzpFp32ArithmeticConfig))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new CodeBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val widen = Module(new Binary32FiniteToBinary64)
  private val divide = Module(new Binary32DivRne)
  private val multiply = Module(new Binary64MulRne)
  private val reconstructConvert = Module(new SignedInt32ToBinary32Rne)
  // Only the arithmetic service used to reproduce the inverse changes.
  // Admission, error proof, and abort behavior remain single-record.
  private val (reconstructIn, reconstructOut) = if (usePipelinedReconstructionMultiplier) {
    val reconstructMultiply = Module(new Binary32MulRne)
    (reconstructMultiply.io.in, reconstructMultiply.io.out)
  } else {
    val reconstructMultiply = Module(new Binary32MulRneIterative(expediteExactNormalScale))
    (reconstructMultiply.io.in, reconstructMultiply.io.out)
  }
  private val proof = Module(new Binary32ExactAbsoluteErrorChecker)

  private val stateReg = RegInit(Idle)
  private val boundBitsReg = Reg(UInt(32.W))
  private val reciprocal32Reg = Reg(UInt(32.W))
  private val reciprocal64Reg = Reg(UInt(64.W))
  private val sampleBitsReg = Reg(UInt(32.W))
  private val sample64Reg = Reg(UInt(64.W))
  private val product64Reg = Reg(UInt(64.W))
  private val frameStartReg = RegInit(false.B)
  private val frameEndReg = RegInit(false.B)
  private val frameOpenReg = RegInit(false.B)
  private val resultReg = Reg(UInt(32.W))
  private val reconstructedIndexReg = Reg(UInt(32.W))
  private val reconstructedBitsReg = Reg(UInt(32.W))

  private def finite32(word: UInt): Bool = word(30, 23) =/= 255.U
  private def fail(status: StreamStatus.Type): Unit = {
    io.error.valid := true.B
    io.error.bits := status
    frameOpenReg := false.B
    stateReg := Idle
  }

  io.cfg.ready := stateReg === Idle
  io.in.ready := stateReg === AwaitSample
  io.out.valid := stateReg === Result
  io.out.bits.codes(0) := resultReg
  io.out.bits.nCodes := 1.U
  io.out.bits.frameStart := frameStartReg
  io.out.bits.frameEnd := frameEndReg
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  widen.io.in.valid :=
    stateReg === LaunchReciprocalWiden || stateReg === LaunchSampleWiden
  widen.io.in.bits.storedBits := Mux(
    stateReg === LaunchReciprocalWiden, reciprocal32Reg, sampleBitsReg)
  widen.io.out.ready :=
    stateReg === WaitReciprocalWiden || stateReg === WaitSampleWiden

  divide.io.in.valid := stateReg === LaunchDivide
  divide.io.in.bits.numeratorBits := "h3f800000".U
  divide.io.in.bits.denominatorBits := boundBitsReg
  divide.io.out.ready := stateReg === WaitDivide

  multiply.io.in.valid := stateReg === LaunchMultiply
  multiply.io.in.bits.lhsBits := sample64Reg
  multiply.io.in.bits.rhsBits := reciprocal64Reg
  multiply.io.out.ready := stateReg === WaitMultiply

  reconstructConvert.io.in.valid := stateReg === LaunchReconstructConvert
  reconstructConvert.io.in.bits.valueBits := resultReg
  reconstructConvert.io.out.ready := stateReg === WaitReconstructConvert
  reconstructIn.valid := stateReg === LaunchReconstructMultiply
  reconstructIn.bits.lhsBits := reconstructedIndexReg
  reconstructIn.bits.rhsBits := boundBitsReg
  reconstructOut.ready := stateReg === WaitReconstructMultiply
  proof.io.in.valid := stateReg === LaunchProof
  proof.io.in.bits.originalBits := sampleBitsReg
  proof.io.in.bits.reconstructedBits := reconstructedBitsReg
  proof.io.in.bits.errorBoundBits := boundBitsReg
  proof.io.out.ready := stateReg === WaitProof

  private val convertInputReady = Wire(Bool())
  private val convertOutputValid = Wire(Bool())
  private val convertOutputBits = Wire(UInt(32.W))
  private val convertOutputIsValid = Wire(Bool())
  if (useSingleStageInt32Converter) {
    val convert = Module(new Binary64ToSignedInt32TowardZeroSingleStage)
    convert.io.in.valid := stateReg === LaunchConvert
    convert.io.in.bits.storedBits := product64Reg
    convert.io.out.ready := stateReg === WaitConvert
    convertInputReady := convert.io.in.ready
    convertOutputValid := convert.io.out.valid
    convertOutputBits := convert.io.out.bits.valueBits
    convertOutputIsValid := convert.io.out.bits.isValid
  } else {
    val convert = Module(new Binary64ToSignedInt32TowardZero)
    convert.io.in.valid := stateReg === LaunchConvert
    convert.io.in.bits.storedBits := product64Reg
    convert.io.out.ready := stateReg === WaitConvert
    convertInputReady := convert.io.in.ready
    convertOutputValid := convert.io.out.valid
    convertOutputBits := convert.io.out.bits.valueBits
    convertOutputIsValid := convert.io.out.bits.isValid
  }

  when(io.cfg.fire) {
    val bound = io.cfg.bits.errorBoundBits
    val supported = finite32(bound) && !bound(31) && bound(30, 0).orR
    frameOpenReg := false.B
    when(supported) {
      boundBitsReg := bound
      stateReg := LaunchDivide
    }.otherwise {
      fail(StreamStatus.UnsupportedConfig)
    }
  }

  when(stateReg === LaunchDivide && divide.io.in.fire) {
    stateReg := WaitDivide
  }
  when(stateReg === WaitDivide && divide.io.out.fire) {
    val quotient = divide.io.out.bits.storedBits
    when(!finite32(quotient)) {
      fail(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      reciprocal32Reg := quotient
      stateReg := LaunchReciprocalWiden
    }
  }
  when(stateReg === LaunchReciprocalWiden && widen.io.in.fire) {
    stateReg := WaitReciprocalWiden
  }
  when(stateReg === WaitReciprocalWiden && widen.io.out.fire) {
    when(widen.io.out.bits.isValid) {
      reciprocal64Reg := widen.io.out.bits.storedBits
      stateReg := AwaitSample
    }.otherwise {
      fail(StreamStatus.ArithmeticOverflow)
    }
  }

  when(io.in.fire) {
    assert(io.in.bits.nSamples === 1.U,
      "upstream SZp FP32 quantizer requires one active lane")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "upstream SZp FP32 quantizer requires exact frameStart")
    sampleBitsReg := io.in.bits.samples(0)
    frameStartReg := io.in.bits.frameStart
    frameEndReg := io.in.bits.frameEnd
    stateReg := LaunchSampleWiden
  }
  when(stateReg === LaunchSampleWiden && widen.io.in.fire) {
    stateReg := WaitSampleWiden
  }
  when(stateReg === WaitSampleWiden && widen.io.out.fire) {
    when(widen.io.out.bits.isValid) {
      sample64Reg := widen.io.out.bits.storedBits
      stateReg := LaunchMultiply
    }.otherwise {
      fail(StreamStatus.ArithmeticOverflow)
    }
  }
  when(stateReg === LaunchMultiply && multiply.io.in.fire) {
    stateReg := WaitMultiply
  }
  when(stateReg === WaitMultiply && multiply.io.out.fire) {
    val product = multiply.io.out.bits.storedBits
    when(product(62, 52) === 2047.U) {
      fail(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      product64Reg := product
      stateReg := LaunchConvert
    }
  }
  when(stateReg === LaunchConvert && convertInputReady) {
    stateReg := WaitConvert
  }
  when(stateReg === WaitConvert && convertOutputValid) {
    when(convertOutputIsValid) {
      resultReg := convertOutputBits
      stateReg := LaunchReconstructConvert
    }.otherwise {
      fail(StreamStatus.ArithmeticOverflow)
    }
  }
  when(stateReg === LaunchReconstructConvert && reconstructConvert.io.in.fire) {
    stateReg := WaitReconstructConvert
  }
  when(stateReg === WaitReconstructConvert && reconstructConvert.io.out.fire) {
    reconstructedIndexReg := reconstructConvert.io.out.bits.storedBits
    stateReg := LaunchReconstructMultiply
  }
  when(stateReg === LaunchReconstructMultiply && reconstructIn.fire) {
    stateReg := WaitReconstructMultiply
  }
  when(stateReg === WaitReconstructMultiply && reconstructOut.fire) {
    val reconstructed = reconstructOut.bits.storedBits
    when(!finite32(reconstructed)) {
      fail(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      reconstructedBitsReg := reconstructed
      stateReg := LaunchProof
    }
  }
  when(stateReg === LaunchProof && proof.io.in.fire) {
    stateReg := WaitProof
  }
  when(stateReg === WaitProof && proof.io.out.fire) {
    when(proof.io.out.bits.proofValid && proof.io.out.bits.pass) {
      stateReg := Result
    }.elsewhen(proof.io.out.bits.proofValid) {
      fail(StreamStatus.ErrorBoundViolation)
    }.otherwise {
      fail(proof.io.out.bits.status)
    }
  }
  when(io.out.fire) {
    frameOpenReg := !frameEndReg
    stateReg := Mux(frameEndReg, Idle, AwaitSample)
  }

  def this(singleStage: Boolean) = this(singleStage, false, false)
  def this(singleStage: Boolean, pipelined: Boolean) = this(singleStage, pipelined, false)
}

/**
  * Exact reconstruction arithmetic for the selected upstream SZp FP32 profile.
  *
  * Each signed-int32 index is converted to binary32 with nearest-even rounding
  * and multiplied by the stored binary32 error bound. This matches the two
  * explicit C conversions in the upstream inverse and preserves markers under
  * arbitrary downstream stalls.
  *
  * `usePipelinedMultiplier` is an elaboration-time architecture choice. Both
  * choices implement the same published binary32 multiply service contract;
  * the default iterative implementation preserves the production profile.
  * The pipelined treatment keeps the surrounding single-owner controller
  * unchanged, so the experiment measures service latency and resource
  * tradeoffs rather than a different SZp schedule.
  */
class SzpFp32Dequantizer(
    val usePipelinedMultiplier: Boolean = false,
    val expediteExactNormalScale: Boolean = false) extends Module {
  def this(pipeline: Boolean) = this(pipeline, false)
  require(!(usePipelinedMultiplier && expediteExactNormalScale),
    "the exact-scale shortcut is an iterative multiplier alternative")
  private object State extends ChiselEnum {
    val Idle, AwaitCode, LaunchConvert, WaitConvert, LaunchMultiply,
        WaitMultiply, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzpFp32ArithmeticConfig))
    val in = Flipped(Decoupled(new CodeBeat(1, 32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val convert = Module(new SignedInt32ToBinary32Rne)
  private val stateReg = RegInit(Idle)
  private val boundBitsReg = Reg(UInt(32.W))
  private val codeBitsReg = Reg(UInt(32.W))
  private val valueBitsReg = Reg(UInt(32.W))
  private val frameStartReg = RegInit(false.B)
  private val frameEndReg = RegInit(false.B)
  private val frameOpenReg = RegInit(false.B)
  private val resultBitsReg = Reg(UInt(32.W))

  private def finite32(word: UInt): Bool = word(30, 23) =/= 255.U
  private def fail(status: StreamStatus.Type): Unit = {
    io.error.valid := true.B
    io.error.bits := status
    frameOpenReg := false.B
    stateReg := Idle
  }

  io.cfg.ready := stateReg === Idle
  io.in.ready := stateReg === AwaitCode
  io.out.valid := stateReg === Result
  io.out.bits.samples(0) := resultBitsReg
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := frameStartReg
  io.out.bits.frameEnd := frameEndReg
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  convert.io.in.valid := stateReg === LaunchConvert
  convert.io.in.bits.valueBits := codeBitsReg
  convert.io.out.ready := stateReg === WaitConvert
  private val multiplyAccepted = Wire(Bool())
  private val multiplyResultAccepted = Wire(Bool())
  private val multiplyResultBits = Wire(UInt(32.W))
  if (usePipelinedMultiplier) {
    val multiply = Module(new Binary32MulRne)
    multiply.io.in.valid := stateReg === LaunchMultiply
    multiply.io.in.bits.lhsBits := valueBitsReg
    multiply.io.in.bits.rhsBits := boundBitsReg
    multiply.io.out.ready := stateReg === WaitMultiply
    multiplyAccepted := multiply.io.in.fire
    multiplyResultAccepted := multiply.io.out.fire
    multiplyResultBits := multiply.io.out.bits.storedBits
  } else {
    val multiply = Module(new Binary32MulRneIterative(expediteExactNormalScale))
    multiply.io.in.valid := stateReg === LaunchMultiply
    multiply.io.in.bits.lhsBits := valueBitsReg
    multiply.io.in.bits.rhsBits := boundBitsReg
    multiply.io.out.ready := stateReg === WaitMultiply
    multiplyAccepted := multiply.io.in.fire
    multiplyResultAccepted := multiply.io.out.fire
    multiplyResultBits := multiply.io.out.bits.storedBits
  }

  when(io.cfg.fire) {
    val bound = io.cfg.bits.errorBoundBits
    val supported = finite32(bound) && !bound(31) && bound(30, 0).orR
    frameOpenReg := false.B
    when(supported) {
      boundBitsReg := bound
      stateReg := AwaitCode
    }.otherwise {
      fail(StreamStatus.UnsupportedConfig)
    }
  }
  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "upstream SZp FP32 dequantizer requires one active lane")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "upstream SZp FP32 dequantizer requires exact frameStart")
    codeBitsReg := io.in.bits.codes(0)
    frameStartReg := io.in.bits.frameStart
    frameEndReg := io.in.bits.frameEnd
    stateReg := LaunchConvert
  }
  when(stateReg === LaunchConvert && convert.io.in.fire) {
    stateReg := WaitConvert
  }
  when(stateReg === WaitConvert && convert.io.out.fire) {
    valueBitsReg := convert.io.out.bits.storedBits
    stateReg := LaunchMultiply
  }
  when(stateReg === LaunchMultiply && multiplyAccepted) {
    stateReg := WaitMultiply
  }
  when(stateReg === WaitMultiply && multiplyResultAccepted) {
    val product = multiplyResultBits
    when(!finite32(product)) {
      fail(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      resultBitsReg := product
      stateReg := Result
    }
  }
  when(io.out.fire) {
    frameOpenReg := !frameEndReg
    stateReg := Mux(frameEndReg, Idle, AwaitCode)
  }
}

object EmitSzpFp32Quantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpFp32Quantizer,
    Array("--target-dir", "build/szp_fp32_quantizer")
  )
}

object EmitSzpFp32Dequantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpFp32Dequantizer,
    Array("--target-dir", "build/szp_fp32_dequantizer")
  )
}
