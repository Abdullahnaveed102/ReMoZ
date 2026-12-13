/*
 * ReMoZ | sperr | SperrFp32PweCompressor256
 *
 * - Inputs: cfg (SperrFp32PweCompressorConfig), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.families.sperr._
import modularhwcomp.protocol._

/** Runtime command for the fixed 16x16 SPERR FP32 PWE profile. */
final class SperrFp32PweCompressorConfig extends Bundle {
  val frameId = UInt(16.W)
  val pweBits = UInt(64.W)
}

/**
  * Complete reference-faithful SPERR v0.8.5 FP32 16x16 PWE compressor.
  *
  * The scheduler composes the verified conditioner, one-level two-dimensional
  * CDF 9/7 transform, PWE analyzer, mid-tread quantizer, SPECK2D coder,
  * reconstruction path, PWE outlier quantizer, SPECK1D coder, and official
  * stream assembler.  Synchronous stores retain only the conditioned source,
  * exact quantized coefficients, pre-outlier reconstruction, and serialized
  * child streams needed by later phases; no frame-wide combinational record
  * crosses the composition.  The reconstruction pass replays the quantizer's
  * exact artifacts rather than redundantly decoding the just-produced SPECK
  * byte stream, which preserves the reference stream while removing a large
  * timing and area cone from the compressor.
  */
class SperrFp32PweCompressor256(
    val moduleId: Int = 840,
    val usePipelinedRneConversion: Boolean = false) extends Module {
  require(moduleId >= 0 && moduleId < (1 << 16))

  private object State extends ChiselEnum {
    val Idle, ConfigureAnalyzer, Capture, AwaitSummary, EncodeMain,
        ConfigureMainInverse, QuantizedReadIssue, QuantizedReadWait,
        QuantizedReadSend,
        AwaitReconstruction, ConfigureOutliers, OutlierReadIssue,
        OutlierReadWait, OutlierSend, AwaitOutlierStream, StoreOutlierByte, SendDescriptor,
        AssembleMainIssue, AssembleMainWait, AssembleMainSend,
        AssembleOutlierIssue, AssembleOutlierWait, AssembleOutlierSend,
        AwaitFrameEnd = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SperrFp32PweCompressorConfig))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
  })

  private val stateReg = RegInit(Idle)
  private val activeReg = RegInit(false.B)
  private val resetChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || resetChildrenReg

  private val conditioner = withReset(childReset) {
    Module(new SperrFp32TileConditioner)
  }
  private val forwardCdf = withReset(childReset) {
    Module(new SperrBinary64Cdf97Transform2D16x16(inverse = false))
  }
  private val analyzer = withReset(childReset) {
    Module(new SperrPweCoefficientAnalyzer16x16(usePipelinedRneConversion))
  }
  private val quantizer = withReset(childReset) {
    Module(new SperrBinary64MidtreadQuantizer(usePipelinedRneConversion))
  }
  private val mainEncoder = withReset(childReset) {
    Module(new SperrSpeck2dUInt16Encoder16x16)
  }
  private val dequantizer = withReset(childReset) {
    Module(new SperrBinary64MidtreadDequantizer)
  }
  private val inverseCdf = withReset(childReset) {
    Module(new SperrBinary64Cdf97Transform2D16x16(inverse = true))
  }
  private val outlierQuantizer = withReset(childReset) {
    Module(new SperrBinary64OutlierQuantizer256(usePipelinedRneConversion))
  }
  private val outlierEncoder = withReset(childReset) {
    Module(new SperrSpeck1dUInt8Encoder256)
  }
  // Keep the child coder's output/state cone local.  This elastic register
  // preserves the Decoupled byte stream exactly while preventing SPECK's
  // frame-end decision from directly driving the parent scheduler and RAM
  // write enable in the same cycle.
  private val outlierEncodedQueue = withReset(childReset) {
    Module(new Queue(new ByteBeat(1), entries = 1, pipe = false, flow = false))
  }
  private val assembler = withReset(childReset) {
    Module(new SperrFp32StreamAssembler)
  }

  private val originalMemory = SyncReadMem(256, UInt(64.W))
  private val quantizedMemory =
    SyncReadMem(256, new SperrQuantizedCoefficient)
  private val reconstructionMemory = SyncReadMem(256, UInt(64.W))
  private val mainMemory = SyncReadMem(4105, UInt(8.W))
  private val outlierMemory = SyncReadMem(1033, UInt(8.W))

  private val configReg = Reg(new SperrFp32PweCompressorConfig)
  private val summaryReg = Reg(new SperrFp32ConditionerSummary)
  private val qReg = Reg(UInt(64.W))
  private val inputCountReg = RegInit(0.U(9.W))
  private val conditionedIndexReg = RegInit(0.U(8.W))
  private val quantizedStoreIndexReg = RegInit(0.U(8.W))
  private val quantizedReplayIndexReg = RegInit(0.U(8.W))
  private val quantizedReplayReg = Reg(new SperrQuantizedCoefficient)
  private val reconstructionIndexReg = RegInit(0.U(8.W))
  private val mainBytesReg = RegInit(0.U(13.W))
  private val mainStoreIndexReg = RegInit(0.U(13.W))
  private val mainReplayIndexReg = RegInit(0.U(13.W))
  private val mainReplayByteReg = Reg(UInt(8.W))
  private val outlierIndexReg = RegInit(0.U(8.W))
  private val originalValueReg = Reg(UInt(64.W))
  private val reconstructionValueReg = Reg(UInt(64.W))
  private val anyCorrectionReg = RegInit(false.B)
  private val outlierBytesReg = RegInit(0.U(11.W))
  private val outlierStoreIndexReg = RegInit(0.U(11.W))
  private val outlierReplayIndexReg = RegInit(0.U(11.W))
  private val outlierReplayByteReg = Reg(UInt(8.W))
  private val outlierEncodedByteReg = Reg(new ByteBeat(1))
  private val outputBytesReg = RegInit(0.U(64.W))
  private val resultReg = Reg(new FrameResult(1))
  private val resultValidReg = RegInit(false.B)

  private def positiveFinite64(bits: UInt): Bool =
    !bits(63) && bits(62, 52) =/= 2047.U && bits(62, 0).orR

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
    resultReg.inputItems := inputCountReg
    resultReg.outputItems(0) := outputBytesReg
    resultReg.outputBytes(0) := outputBytesReg
    resultReg.blockCount := Mux(status === StreamStatus.Success, 1.U, 0.U)
    resultValidReg := true.B
  }

  when(io.cfg.fire) {
    configReg := io.cfg.bits
    inputCountReg := 0.U
    conditionedIndexReg := 0.U
    quantizedStoreIndexReg := 0.U
    quantizedReplayIndexReg := 0.U
    reconstructionIndexReg := 0.U
    mainBytesReg := 0.U
    mainStoreIndexReg := 0.U
    mainReplayIndexReg := 0.U
    outlierIndexReg := 0.U
    anyCorrectionReg := false.B
    outlierBytesReg := 0.U
    outlierStoreIndexReg := 0.U
    outlierReplayIndexReg := 0.U
    outputBytesReg := 0.U
    when(positiveFinite64(io.cfg.bits.pweBits)) {
      activeReg := true.B
      stateReg := ConfigureAnalyzer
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

  analyzer.io.pwe.valid := activeReg && stateReg === ConfigureAnalyzer
  analyzer.io.pwe.bits := configReg.pweBits
  when(analyzer.io.pwe.fire) { stateReg := Capture }

  conditioner.io.in.valid := activeReg && stateReg === Capture && io.in.valid
  conditioner.io.in.bits := io.in.bits
  io.in.ready := activeReg && stateReg === Capture && conditioner.io.in.ready
  when(io.in.fire) {
    inputCountReg := inputCountReg + io.in.bits.nSamples
    when(io.in.bits.frameEnd) { stateReg := AwaitSummary }
  }

  conditioner.io.summary.ready := activeReg && stateReg === AwaitSummary
  when(conditioner.io.summary.fire) {
    summaryReg := conditioner.io.summary.bits
    stateReg := Mux(conditioner.io.summary.bits.isConstant,
      SendDescriptor, EncodeMain)
  }

  // Conditioned source -> forward CDF -> PWE analyzer.
  forwardCdf.io.in.valid := activeReg && stateReg === EncodeMain &&
    conditioner.io.out.valid
  forwardCdf.io.in.bits := conditioner.io.out.bits
  conditioner.io.out.ready := activeReg && stateReg === EncodeMain &&
    forwardCdf.io.in.ready
  when(conditioner.io.out.fire) {
    originalMemory.write(
      conditionedIndexReg, conditioner.io.out.bits.samples(0))
    conditionedIndexReg := conditionedIndexReg + 1.U
  }
  analyzer.io.in.valid := activeReg && stateReg === EncodeMain &&
    forwardCdf.io.out.valid
  analyzer.io.in.bits := forwardCdf.io.out.bits
  forwardCdf.io.out.ready := activeReg && stateReg === EncodeMain &&
    analyzer.io.in.ready

  private val analyzerProfileValid =
    analyzer.io.metadata.bits.integerWidthBytes <= 2.U
  analyzer.io.metadata.ready := activeReg && stateReg === EncodeMain &&
    Mux(analyzerProfileValid, quantizer.io.cfg.ready, true.B)
  quantizer.io.cfg.valid := activeReg && stateReg === EncodeMain &&
    analyzer.io.metadata.valid && analyzerProfileValid
  quantizer.io.cfg.bits.qBits := analyzer.io.metadata.bits.qBits
  when(analyzer.io.metadata.fire && analyzerProfileValid) {
    qReg := analyzer.io.metadata.bits.qBits
  }

  quantizer.io.in.valid := activeReg && stateReg === EncodeMain &&
    analyzer.io.replay.valid
  quantizer.io.in.bits := analyzer.io.replay.bits
  analyzer.io.replay.ready := activeReg && stateReg === EncodeMain &&
    quantizer.io.in.ready
  mainEncoder.io.in.valid := activeReg && stateReg === EncodeMain &&
    quantizer.io.out.valid
  mainEncoder.io.in.bits := quantizer.io.out.bits
  quantizer.io.out.ready := activeReg && stateReg === EncodeMain &&
    mainEncoder.io.in.ready
  when(quantizer.io.out.fire) {
    quantizedMemory.write(quantizedStoreIndexReg, quantizer.io.out.bits)
    quantizedStoreIndexReg := quantizedStoreIndexReg + 1.U
  }
  mainEncoder.io.out.ready := activeReg && stateReg === EncodeMain
  when(mainEncoder.io.out.fire) {
    mainMemory.write(mainStoreIndexReg, mainEncoder.io.out.bits.data)
    when(mainEncoder.io.out.bits.frameEnd) {
      mainBytesReg := mainStoreIndexReg + 1.U
      mainStoreIndexReg := 0.U
      stateReg := ConfigureMainInverse
    }.otherwise {
      mainStoreIndexReg := mainStoreIndexReg + 1.U
    }
  }

  dequantizer.io.cfg.valid :=
    activeReg && stateReg === ConfigureMainInverse
  dequantizer.io.cfg.bits.qBits := qReg
  when(dequantizer.io.cfg.fire) {
    quantizedReplayIndexReg := 0.U
    stateReg := QuantizedReadIssue
  }

  private val quantizedReadData = quantizedMemory.read(
    quantizedReplayIndexReg,
    activeReg && stateReg === QuantizedReadIssue)
  when(activeReg && stateReg === QuantizedReadIssue) {
    stateReg := QuantizedReadWait
  }
  when(activeReg && stateReg === QuantizedReadWait) {
    quantizedReplayReg := quantizedReadData
    stateReg := QuantizedReadSend
  }
  dequantizer.io.in.valid := activeReg && stateReg === QuantizedReadSend
  dequantizer.io.in.bits := quantizedReplayReg
  when(dequantizer.io.in.fire) {
    when(quantizedReplayReg.frameEnd) {
      quantizedReplayIndexReg := 0.U
      stateReg := AwaitReconstruction
    }.otherwise {
      quantizedReplayIndexReg := quantizedReplayIndexReg + 1.U
      stateReg := QuantizedReadIssue
    }
  }

  inverseCdf.io.in <> dequantizer.io.out
  inverseCdf.io.out.ready := activeReg && stateReg === AwaitReconstruction
  when(inverseCdf.io.out.fire) {
    reconstructionMemory.write(
      reconstructionIndexReg, inverseCdf.io.out.bits.samples(0))
    when(inverseCdf.io.out.bits.frameEnd) {
      reconstructionIndexReg := 0.U
      stateReg := ConfigureOutliers
    }.otherwise {
      reconstructionIndexReg := reconstructionIndexReg + 1.U
    }
  }

  outlierQuantizer.io.cfg.valid :=
    activeReg && stateReg === ConfigureOutliers
  outlierQuantizer.io.cfg.bits.pweBits := configReg.pweBits
  when(outlierQuantizer.io.cfg.fire) {
    outlierIndexReg := 0.U
    stateReg := OutlierReadIssue
  }

  private val originalReadData = originalMemory.read(
    outlierIndexReg, activeReg && stateReg === OutlierReadIssue)
  private val reconstructionReadData = reconstructionMemory.read(
    outlierIndexReg, activeReg && stateReg === OutlierReadIssue)
  when(activeReg && stateReg === OutlierReadIssue) {
    stateReg := OutlierReadWait
  }
  when(activeReg && stateReg === OutlierReadWait) {
    originalValueReg := originalReadData
    reconstructionValueReg := reconstructionReadData
    stateReg := OutlierSend
  }
  outlierQuantizer.io.in.valid := activeReg && stateReg === OutlierSend
  outlierQuantizer.io.in.bits.originalBits := originalValueReg
  outlierQuantizer.io.in.bits.reconstructedBits := reconstructionValueReg
  outlierQuantizer.io.in.bits.frameStart := outlierIndexReg === 0.U
  outlierQuantizer.io.in.bits.frameEnd := outlierIndexReg === 255.U
  when(outlierQuantizer.io.in.fire) {
    when(outlierIndexReg === 255.U) {
      outlierIndexReg := 0.U
      stateReg := AwaitOutlierStream
    }.otherwise {
      outlierIndexReg := outlierIndexReg + 1.U
      stateReg := OutlierReadIssue
    }
  }

  outlierEncoder.io.in <> outlierQuantizer.io.out
  outlierEncodedQueue.io.enq <> outlierEncoder.io.out
  when(outlierQuantizer.io.out.fire) {
    anyCorrectionReg :=
      anyCorrectionReg || outlierQuantizer.io.out.bits.magnitude.orR
  }
  outlierEncodedQueue.io.deq.ready :=
    activeReg && stateReg === AwaitOutlierStream
  when(outlierEncodedQueue.io.deq.fire) {
    outlierEncodedByteReg := outlierEncodedQueue.io.deq.bits
    stateReg := StoreOutlierByte
  }
  when(activeReg && stateReg === StoreOutlierByte) {
    when(anyCorrectionReg) {
      outlierMemory.write(
        outlierStoreIndexReg, outlierEncodedByteReg.data)
    }
    when(outlierEncodedByteReg.frameEnd) {
      outlierBytesReg := Mux(
        anyCorrectionReg, outlierStoreIndexReg + 1.U, 0.U)
      outlierStoreIndexReg := 0.U
      stateReg := SendDescriptor
    }.otherwise {
      when(anyCorrectionReg) {
        outlierStoreIndexReg := outlierStoreIndexReg + 1.U
      }
      stateReg := AwaitOutlierStream
    }
  }

  assembler.io.descriptor.valid :=
    activeReg && stateReg === SendDescriptor
  assembler.io.descriptor.bits.isConstant := summaryReg.isConstant
  assembler.io.descriptor.bits.meanOrConstantBits :=
    summaryReg.meanOrConstantBits
  assembler.io.descriptor.bits.qBits := Mux(summaryReg.isConstant, 0.U, qReg)
  assembler.io.descriptor.bits.mainBytes :=
    Mux(summaryReg.isConstant, 0.U, mainBytesReg)
  assembler.io.descriptor.bits.outlierBytes :=
    Mux(summaryReg.isConstant, 0.U, outlierBytesReg)
  when(assembler.io.descriptor.fire) {
    when(summaryReg.isConstant) {
      stateReg := AwaitFrameEnd
    }.otherwise {
      mainReplayIndexReg := 0.U
      stateReg := AssembleMainIssue
    }
  }

  private val assemblyMainReadData = mainMemory.read(
    mainReplayIndexReg, activeReg && stateReg === AssembleMainIssue)
  when(activeReg && stateReg === AssembleMainIssue) {
    stateReg := AssembleMainWait
  }
  when(activeReg && stateReg === AssembleMainWait) {
    mainReplayByteReg := assemblyMainReadData
    stateReg := AssembleMainSend
  }
  assembler.io.mainIn.valid := activeReg && stateReg === AssembleMainSend
  assembler.io.mainIn.bits.data := mainReplayByteReg
  assembler.io.mainIn.bits.nBytes := 1.U
  assembler.io.mainIn.bits.frameStart := mainReplayIndexReg === 0.U
  assembler.io.mainIn.bits.frameEnd :=
    mainReplayIndexReg + 1.U === mainBytesReg
  when(assembler.io.mainIn.fire) {
    when(mainReplayIndexReg + 1.U === mainBytesReg) {
      mainReplayIndexReg := 0.U
      when(outlierBytesReg === 0.U) {
        stateReg := AwaitFrameEnd
      }.otherwise {
        outlierReplayIndexReg := 0.U
        stateReg := AssembleOutlierIssue
      }
    }.otherwise {
      mainReplayIndexReg := mainReplayIndexReg + 1.U
      stateReg := AssembleMainIssue
    }
  }

  private val assemblyOutlierReadData = outlierMemory.read(
    outlierReplayIndexReg,
    activeReg && stateReg === AssembleOutlierIssue)
  when(activeReg && stateReg === AssembleOutlierIssue) {
    stateReg := AssembleOutlierWait
  }
  when(activeReg && stateReg === AssembleOutlierWait) {
    outlierReplayByteReg := assemblyOutlierReadData
    stateReg := AssembleOutlierSend
  }
  assembler.io.outlierIn.valid :=
    activeReg && stateReg === AssembleOutlierSend
  assembler.io.outlierIn.bits.data := outlierReplayByteReg
  assembler.io.outlierIn.bits.nBytes := 1.U
  assembler.io.outlierIn.bits.frameStart := outlierReplayIndexReg === 0.U
  assembler.io.outlierIn.bits.frameEnd :=
    outlierReplayIndexReg + 1.U === outlierBytesReg
  when(assembler.io.outlierIn.fire) {
    when(outlierReplayIndexReg + 1.U === outlierBytesReg) {
      outlierReplayIndexReg := 0.U
      stateReg := AwaitFrameEnd
    }.otherwise {
      outlierReplayIndexReg := outlierReplayIndexReg + 1.U
      stateReg := AssembleOutlierIssue
    }
  }

  io.out.valid := activeReg && assembler.io.out.valid
  io.out.bits := assembler.io.out.bits
  assembler.io.out.ready := activeReg && io.out.ready
  when(io.out.fire) {
    outputBytesReg := outputBytesReg + io.out.bits.nBytes
    when(io.out.bits.frameEnd) {
      outputBytesReg := outputBytesReg + io.out.bits.nBytes
      finish(StreamStatus.Success)
      resultReg.outputItems(0) := outputBytesReg + io.out.bits.nBytes
      resultReg.outputBytes(0) := outputBytesReg + io.out.bits.nBytes
    }
  }

  private val profileRejected = activeReg && stateReg === EncodeMain &&
    analyzer.io.metadata.fire && !analyzerProfileValid
  private val childErrors = Seq(
    conditioner.io.error, forwardCdf.io.error, analyzer.io.error,
    quantizer.io.error, mainEncoder.io.error, dequantizer.io.error,
    inverseCdf.io.error, outlierQuantizer.io.error,
    outlierEncoder.io.error, assembler.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  // Register the family-wide error boundary before it can terminate the
  // scheduler. Besides retaining one-cycle child pulses, this prevents a
  // child's internal error cone from crossing unrelated pipelines and driving
  // the top-level state registers in the same cycle.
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
  when(profileRejected) { finish(StreamStatus.CapacityExceeded) }
  when(io.cfg.fire) { childErrorPendingReg := false.B }
}

object EmitSperrFp32PweCompressor256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrFp32PweCompressor256(usePipelinedRneConversion = true),
    Array("--target-dir", "build/sperr_fp32_pwe_compressor256"))
}

object EmitSperrFp32PweCompressor256IterativeRneBaseline extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrFp32PweCompressor256(usePipelinedRneConversion = false),
    Array("--target-dir",
      "build/sperr_fp32_pwe_compressor256_iterative_rne_baseline"))
}

object EmitSperrFp32PweCompressor256PipelinedRneConversion extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrFp32PweCompressor256(usePipelinedRneConversion = true),
    Array("--target-dir",
      "build/sperr_fp32_pwe_compressor256_pipelined_rne_conversion"))
}
