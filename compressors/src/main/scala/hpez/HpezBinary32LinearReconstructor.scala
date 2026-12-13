/*
 * ReMoZ | hpez | HpezBinary32LinearReconstructor
 *
 * - Inputs: cfg (HpezBinary32QuantizerConfig), in (HpezBinary32RecoverySample).
 * - Outputs: cfgError (StreamStatus), out (HpezBinary32ReconstructedSample).
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.quantization.Binary32SignedCoefficientScaleAddRne

/** One HPEZ inverse record after the matching prediction has been regenerated. */
final class HpezBinary32RecoverySample extends Bundle {
  val quantIndex = UInt(16.W)
  val predictedBits = UInt(32.W)
  val unpredictableBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/** One reconstructed HPEZ binary32 sample. */
final class HpezBinary32ReconstructedSample extends Bundle {
  val reconstructedBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * Decoder-side inverse of the reference HPEZ binary32 quantization rule.
  *
  * Index zero selects the exact raw FP32 side word. Every nonzero index maps to
  * coefficient 2*(index-32768), then uses the same reusable independently
  * rounded binary64 multiply/add and one binary32 narrowing as compression.
  * The bound may be changed between level records, matching HPEZ traversal.
  */
class HpezBinary32LinearReconstructor extends Module {
  private object State extends ChiselEnum {
    val Idle, LaunchReconstruct, WaitReconstruct, PublishRaw,
        PublishInvalid, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new HpezBinary32QuantizerConfig))
    val cfgError = Valid(StreamStatus())
    val in = Flipped(Decoupled(new HpezBinary32RecoverySample))
    val out = Decoupled(new HpezBinary32ReconstructedSample)
  })

  private val reconstruct =
    Module(new Binary32SignedCoefficientScaleAddRne)
  private val stateReg = RegInit(Idle)
  private val configuredReg = RegInit(false.B)
  private val frameOpenReg = RegInit(false.B)
  private val frameIdReg = RegInit(0.U(16.W))
  private val levelReg = RegInit(0.U(3.W))
  private val errorBoundReg = RegInit(0.U(64.W))
  private val requestReg = Reg(new HpezBinary32RecoverySample)
  private val coefficientReg = Reg(SInt(32.W))
  private val invalidStatusReg = RegInit(StreamStatus.ProtocolViolation)
  private val resultReg = Reg(new HpezBinary32ReconstructedSample)

  reconstruct.io.in.valid := false.B
  reconstruct.io.in.bits.predictionBits := 0.U
  reconstruct.io.in.bits.coefficient := 0.S
  reconstruct.io.in.bits.scaleBits := 0.U
  reconstruct.io.out.ready := false.B

  io.cfg.ready := stateReg === Idle
  io.cfgError.valid := false.B
  io.cfgError.bits := StreamStatus.Success
  io.in.ready := stateReg === Idle && configuredReg && !io.cfg.valid
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private def finite32(bits: UInt): Bool = bits(30, 23) =/= 255.U
  private def positiveFinite64(bits: UInt): Bool =
    !bits(63) && bits(62, 52) =/= 2047.U && bits(62, 0).orR

  private def publishInvalid(): Unit = {
    resultReg.reconstructedBits := 0.U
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
      configuredReg := true.B
    }.otherwise {
      configuredReg := false.B
      io.cfgError.valid := true.B
      io.cfgError.bits := StreamStatus.UnsupportedConfig
    }
  }

  when(io.in.fire) {
    requestReg := io.in.bits
    val markersValid = io.in.bits.frameStart === !frameOpenReg
    val requestValid = io.in.bits.isValid &&
      io.in.bits.status === StreamStatus.Success
    val raw = io.in.bits.quantIndex === 0.U
    val representationValid = raw ||
      (io.in.bits.unpredictableBits === 0.U &&
        finite32(io.in.bits.predictedBits))
    when(!markersValid || !requestValid || !representationValid) {
      invalidStatusReg := Mux(
        !markersValid, StreamStatus.ProtocolViolation,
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
      when(raw) {
        stateReg := PublishRaw
      }.otherwise {
        val offset = io.in.bits.quantIndex.zext - 32768.S(17.W)
        coefficientReg := (offset << 1).asSInt
        stateReg := LaunchReconstruct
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
      when(reconstruct.io.out.bits.isValid) {
        resultReg.reconstructedBits :=
          reconstruct.io.out.bits.reconstructedBits
        resultReg.arithmeticExceptionFlags :=
          requestReg.arithmeticExceptionFlags |
            reconstruct.io.out.bits.exceptionFlags
        resultReg.isValid := true.B
        resultReg.status := StreamStatus.Success
        resultReg.frameStart := requestReg.frameStart
        resultReg.frameEnd := requestReg.frameEnd
        stateReg := Result
      }.otherwise {
        invalidStatusReg := StreamStatus.ArithmeticOverflow
        stateReg := PublishInvalid
      }
    }
  }

  when(stateReg === PublishRaw) {
    resultReg.reconstructedBits := requestReg.unpredictableBits
    resultReg.arithmeticExceptionFlags :=
      requestReg.arithmeticExceptionFlags
    resultReg.isValid := true.B
    resultReg.status := StreamStatus.Success
    resultReg.frameStart := requestReg.frameStart
    resultReg.frameEnd := requestReg.frameEnd
    stateReg := Result
  }
  when(stateReg === PublishInvalid) { publishInvalid() }
  when(io.out.fire) { stateReg := Idle }
}

object EmitHpezBinary32LinearReconstructor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezBinary32LinearReconstructor,
    Array("--target-dir", "build/hpez_binary32_linear_reconstructor"))
}
