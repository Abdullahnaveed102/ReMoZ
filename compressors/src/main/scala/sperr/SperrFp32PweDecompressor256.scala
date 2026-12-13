/*
 * ReMoZ | sperr | SperrFp32PweDecompressor256
 *
 * - Inputs: cfg (SperrFp32PweDecompressorConfig), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.families.sperr._
import modularhwcomp.protocol._
import modularhwcomp.quantization.Binary64DivRne

/** Runtime command for the fixed reciprocal SPERR FP32 PWE profile. */
final class SperrFp32PweDecompressorConfig extends Bundle {
  val frameId = UInt(16.W)
  /** Zero selects marker-delimited input; otherwise this is the exact byte count. */
  val inputBytes = UInt(13.W)
}

/**
  * Complete reciprocal SPERR v0.8.5 FP32 16x16 PWE decompressor.
  *
  * The official-file parser validates and separates the conditioner, SPECK2D,
  * and optional SPECK1D records.  Main coefficients are decoded, dequantized,
  * and inverse transformed into a synchronous reconstruction store.  The store
  * is then replayed either directly or joined position-for-position with the
  * decoded outlier field before the exact tile restorer emits FP32 samples.
  */
class SperrFp32PweDecompressor256(val moduleId: Int = 841) extends Module {
  require(moduleId >= 0 && moduleId < (1 << 16))

  private object State extends ChiselEnum {
    val Idle, LoadInput, AwaitDescriptor, SendRestorerSummary,
        ConfigureDequantizer, LaunchPweDivide, WaitPweDivide, DecodeMain,
        AwaitReconstruction, ConfigureCorrector, DecodeOutliers,
        PlainReadIssue, PlainReadWait, PlainReadSend,
        CorrectedReadIssue, CorrectedReadWait, CorrectedReadSend,
        AwaitOutput = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SperrFp32PweDecompressorConfig))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val result = Decoupled(new FrameResult(1))
  })

  private val stateReg = RegInit(Idle)
  private val activeReg = RegInit(false.B)
  private val resetChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || resetChildrenReg

  private val parser = withReset(childReset) {
    Module(new SperrFp32StreamParser)
  }
  private val mainDecoder = withReset(childReset) {
    Module(new SperrSpeck2dUInt16Decoder16x16)
  }
  private val dequantizer = withReset(childReset) {
    Module(new SperrBinary64MidtreadDequantizer)
  }
  private val inverseCdf = withReset(childReset) {
    Module(new SperrBinary64Cdf97Transform2D16x16(inverse = true))
  }
  private val pweDivide = withReset(childReset) {
    Module(new Binary64DivRne)
  }
  private val outlierDecoder = withReset(childReset) {
    Module(new SperrSpeck1dUInt8Decoder256)
  }
  private val corrector = withReset(childReset) {
    Module(new SperrBinary64OutlierCorrector256)
  }
  private val restorer = withReset(childReset) {
    Module(new SperrFp32TileRestorer)
  }
  private val reconstructionMemory = SyncReadMem(256, UInt(64.W))

  private val configReg = Reg(new SperrFp32PweDecompressorConfig)
  private val descriptorReg = Reg(new SperrFp32StreamDescriptor)
  private val pweReg = Reg(UInt(64.W))
  private val inputBytesReg = RegInit(0.U(13.W))
  private val reconstructionIndexReg = RegInit(0.U(8.W))
  private val replayIndexReg = RegInit(0.U(8.W))
  private val replayValueReg = Reg(UInt(64.W))
  private val outputSamplesReg = RegInit(0.U(9.W))
  private val resultReg = Reg(new FrameResult(1))
  private val resultValidReg = RegInit(false.B)

  resetChildrenReg := false.B
  io.cfg.ready := stateReg === Idle && !activeReg && !resultValidReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  private def finish(status: StreamStatus.Type): Unit = {
    activeReg := false.B
    stateReg := Idle
    resetChildrenReg := true.B
    resultReg.frameId := configReg.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg
    resultReg.outputItems(0) := outputSamplesReg
    resultReg.outputBytes(0) := outputSamplesReg << 2
    resultReg.blockCount := Mux(status === StreamStatus.Success, 1.U, 0.U)
    resultValidReg := true.B
  }

  when(io.cfg.fire) {
    configReg := io.cfg.bits
    inputBytesReg := 0.U
    reconstructionIndexReg := 0.U
    replayIndexReg := 0.U
    outputSamplesReg := 0.U
    when(io.cfg.bits.inputBytes <= (27 + 4105 + 1033).U) {
      activeReg := true.B
      stateReg := LoadInput
    }.otherwise {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  private val nextInputBytes = inputBytesReg + 1.U
  private val knownCount = configReg.inputBytes =/= 0.U
  private val externalEnvelopeValid = io.in.bits.nBytes === 1.U &&
    io.in.bits.frameStart === (inputBytesReg === 0.U) &&
    (!knownCount || (inputBytesReg < configReg.inputBytes &&
      io.in.bits.frameEnd === (nextInputBytes === configReg.inputBytes)))
  parser.io.in.valid := activeReg && stateReg === LoadInput && io.in.valid &&
    externalEnvelopeValid
  parser.io.in.bits := io.in.bits
  io.in.ready := activeReg && stateReg === LoadInput &&
    Mux(externalEnvelopeValid, parser.io.in.ready, true.B)
  when(io.in.fire) {
    inputBytesReg := nextInputBytes
    when(!externalEnvelopeValid) {
      finish(StreamStatus.MalformedStream)
    }.elsewhen(io.in.bits.frameEnd) {
      stateReg := AwaitDescriptor
    }
  }

  parser.io.descriptor.ready := activeReg && stateReg === AwaitDescriptor
  when(parser.io.descriptor.fire) {
    descriptorReg := parser.io.descriptor.bits
    stateReg := SendRestorerSummary
  }

  restorer.io.summary.valid :=
    activeReg && stateReg === SendRestorerSummary
  restorer.io.summary.bits.isConstant := descriptorReg.isConstant
  restorer.io.summary.bits.meanOrConstantBits :=
    descriptorReg.meanOrConstantBits
  restorer.io.summary.bits.sampleCount := 256.U
  restorer.io.summary.bits.exceptionFlags := 0.U
  when(restorer.io.summary.fire) {
    stateReg := Mux(descriptorReg.isConstant,
      AwaitOutput, ConfigureDequantizer)
  }

  dequantizer.io.cfg.valid :=
    activeReg && stateReg === ConfigureDequantizer
  dequantizer.io.cfg.bits.qBits := descriptorReg.qBits
  when(dequantizer.io.cfg.fire) {
    stateReg := Mux(descriptorReg.outlierBytes === 0.U,
      DecodeMain, LaunchPweDivide)
  }

  pweDivide.io.in.valid := activeReg && stateReg === LaunchPweDivide
  pweDivide.io.in.bits.numeratorBits := descriptorReg.qBits
  pweDivide.io.in.bits.denominatorBits := "h3ff8000000000000".U
  pweDivide.io.out.ready := activeReg && stateReg === WaitPweDivide
  when(pweDivide.io.in.fire) { stateReg := WaitPweDivide }
  when(pweDivide.io.out.fire) {
    when(pweDivide.io.out.bits.storedBits(62, 52) === 2047.U ||
        !pweDivide.io.out.bits.storedBits(62, 0).orR ||
        pweDivide.io.out.bits.storedBits(63)) {
      finish(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      pweReg := pweDivide.io.out.bits.storedBits
      stateReg := DecodeMain
    }
  }

  mainDecoder.io.in.valid := activeReg && stateReg === DecodeMain &&
    parser.io.mainOut.valid
  mainDecoder.io.in.bits := parser.io.mainOut.bits
  parser.io.mainOut.ready := activeReg && stateReg === DecodeMain &&
    mainDecoder.io.in.ready
  when(parser.io.mainOut.fire && parser.io.mainOut.bits.frameEnd) {
    stateReg := AwaitReconstruction
  }

  dequantizer.io.in <> mainDecoder.io.out
  inverseCdf.io.in <> dequantizer.io.out
  inverseCdf.io.out.ready := activeReg && stateReg === AwaitReconstruction
  when(inverseCdf.io.out.fire) {
    reconstructionMemory.write(
      reconstructionIndexReg, inverseCdf.io.out.bits.samples(0))
    when(inverseCdf.io.out.bits.frameEnd) {
      reconstructionIndexReg := 0.U
      replayIndexReg := 0.U
      stateReg := Mux(descriptorReg.outlierBytes === 0.U,
        PlainReadIssue, ConfigureCorrector)
    }.otherwise {
      reconstructionIndexReg := reconstructionIndexReg + 1.U
    }
  }

  corrector.io.cfg.valid := activeReg && stateReg === ConfigureCorrector
  corrector.io.cfg.bits.pweBits := pweReg
  when(corrector.io.cfg.fire) { stateReg := DecodeOutliers }

  outlierDecoder.io.in.valid := activeReg && stateReg === DecodeOutliers &&
    parser.io.outlierOut.valid
  outlierDecoder.io.in.bits := parser.io.outlierOut.bits
  parser.io.outlierOut.ready := activeReg && stateReg === DecodeOutliers &&
    outlierDecoder.io.in.ready
  when(parser.io.outlierOut.fire && parser.io.outlierOut.bits.frameEnd) {
    replayIndexReg := 0.U
    stateReg := CorrectedReadIssue
  }

  private val plainReadData = reconstructionMemory.read(
    replayIndexReg, activeReg && stateReg === PlainReadIssue)
  when(activeReg && stateReg === PlainReadIssue) {
    stateReg := PlainReadWait
  }
  when(activeReg && stateReg === PlainReadWait) {
    replayValueReg := plainReadData
    stateReg := PlainReadSend
  }

  private val correctedReadData = reconstructionMemory.read(
    replayIndexReg, activeReg && stateReg === CorrectedReadIssue)
  when(activeReg && stateReg === CorrectedReadIssue) {
    stateReg := CorrectedReadWait
  }
  when(activeReg && stateReg === CorrectedReadWait) {
    replayValueReg := correctedReadData
    stateReg := CorrectedReadSend
  }

  corrector.io.in.valid := activeReg && stateReg === CorrectedReadSend &&
    outlierDecoder.io.out.valid
  corrector.io.in.bits.reconstructedBits := replayValueReg
  corrector.io.in.bits.magnitude := outlierDecoder.io.out.bits.magnitude(7, 0)
  corrector.io.in.bits.nonnegative := outlierDecoder.io.out.bits.nonnegative
  corrector.io.in.bits.exceptionFlags :=
    outlierDecoder.io.out.bits.exceptionFlags
  corrector.io.in.bits.frameStart := replayIndexReg === 0.U
  corrector.io.in.bits.frameEnd := replayIndexReg === 255.U
  outlierDecoder.io.out.ready := activeReg &&
    stateReg === CorrectedReadSend && corrector.io.in.ready
  when(corrector.io.in.fire) {
    when(replayIndexReg === 255.U) {
      replayIndexReg := 0.U
      stateReg := AwaitOutput
    }.otherwise {
      replayIndexReg := replayIndexReg + 1.U
      stateReg := CorrectedReadIssue
    }
  }

  private val plainSelected = activeReg && stateReg === PlainReadSend
  private val correctedSelected = activeReg && corrector.io.out.valid
  restorer.io.in.valid := plainSelected || correctedSelected
  restorer.io.in.bits.samples(0) := Mux(
    plainSelected, replayValueReg, corrector.io.out.bits.samples(0))
  restorer.io.in.bits.nSamples := 1.U
  restorer.io.in.bits.frameStart := Mux(
    plainSelected, replayIndexReg === 0.U, corrector.io.out.bits.frameStart)
  restorer.io.in.bits.frameEnd := Mux(
    plainSelected, replayIndexReg === 255.U, corrector.io.out.bits.frameEnd)
  corrector.io.out.ready := activeReg && !plainSelected && restorer.io.in.ready
  when(plainSelected && restorer.io.in.fire) {
    when(replayIndexReg === 255.U) {
      replayIndexReg := 0.U
      stateReg := AwaitOutput
    }.otherwise {
      replayIndexReg := replayIndexReg + 1.U
      stateReg := PlainReadIssue
    }
  }

  io.out.valid := activeReg && restorer.io.out.valid
  io.out.bits := restorer.io.out.bits
  restorer.io.out.ready := activeReg && io.out.ready
  when(io.out.fire) {
    outputSamplesReg := outputSamplesReg + io.out.bits.nSamples
    when(io.out.bits.frameEnd) {
      outputSamplesReg := outputSamplesReg + io.out.bits.nSamples
      finish(StreamStatus.Success)
      resultReg.outputItems(0) := outputSamplesReg + io.out.bits.nSamples
      resultReg.outputBytes(0) :=
        (outputSamplesReg + io.out.bits.nSamples) << 2
    }
  }

  private val childErrors = Seq(
    parser.io.error, mainDecoder.io.error, dequantizer.io.error,
    inverseCdf.io.error, outlierDecoder.io.error, corrector.io.error,
    restorer.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  // Termination is intentionally one registered boundary after child error
  // reporting. This retains pulse/status information while avoiding a
  // combinational path through every inverse stage into the scheduler state.
  private val childErrorPendingReg = RegInit(false.B)
  private val childErrorStatusReg = RegInit(StreamStatus.InternalError)
  when(activeReg && childError && !childErrorPendingReg) {
    childErrorPendingReg := true.B
    childErrorStatusReg := childErrorStatus
  }
  when(activeReg && childErrorPendingReg) {
    childErrorPendingReg := false.B
    finish(childErrorStatusReg)
  }
  when(io.cfg.fire) { childErrorPendingReg := false.B }
}

object EmitSperrFp32PweDecompressor256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrFp32PweDecompressor256,
    Array("--target-dir", "build/sperr_fp32_pwe_decompressor256"))
}
