/*
 * ReMoZ | sz3 | Sz3ExternalFileCodec
 *
 * Complete signed-int32 sample-to-SZ3-file controller around external Zstd.
 * - Method: publishResult.
 */

package modularhwcomp.pipelines.sz3
import modularhwcomp.families.sz3.Sz3DisplacementSchedule

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  PositiveBinary32ToBinary64Exact,
  PositiveUInt32ToBinary64
}
import modularhwcomp.formats.sz3.{
  Sz3ExternalFileReader,
  Sz3ExternalFileWriter,
  Sz3LocalSavedConfigConstants
}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/**
  * Complete signed-int32 sample-to-SZ3-file controller around external Zstd.
  *
  * The controller owns every SZ3-specific stage and exact file byte. Zstd
  * remains an explicit replaceable engine: `zstdRequest` and `zstdInput`
  * describe its uncompressed transaction, while `zstdResponse` must precede
  * the returned `zstdOutput` bytes. Repeated lengths and frame identity are
  * checked before the final file writer is allowed to emit anything.
  * Its tree-builder, histogram, parent-table, dense/side, quantizer, trusted
  * codebook/tree, registered handoff, family-prevalidation, and early-result
  * choices are forwarded to the staged core; external-Zstd and final-file
  * contracts remain identical.
  */
class Sz3SampleToExternalFileCompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxStagedBytes: Int = 8192,
    val maxCompressedBytes: Int = 8192,
    val moduleId: Int = 474,
    val useIterativeHuffmanBuilder: Boolean = false,
    val usePipelinedSparseHistogram: Boolean = false,
    val useParentTableCodebookConverter: Boolean = false,
    val useEagerCaptureDenseSideReader: Boolean = false,
    val useIterativeQuantizer: Boolean = false,
    val useRegisteredVisitHandoff: Boolean = false,
    val useTrustedCodebookHandoff: Boolean = false,
    val useRegisteredDenseSideHandoff: Boolean = false,
    val useRegisteredDenseSidePrevalidation: Boolean = false,
    val useRegisteredDenseIndexHandoff: Boolean = false,
    val useTrustedTreeSerialization: Boolean = false,
    val useEarlySuccessResultPreparation: Boolean = false,
    val useRegisteredEntropyReplayHandoff: Boolean = false,
    val useRegisteredStorageMetadataHandoff: Boolean = false,
    val useRegisteredEntropyTreeHandoff: Boolean = false,
    val useRegisteredStagedOutputHandoff: Boolean = false,
    val useIsolatedStagedOutputReady: Boolean = false,
    val useRegisteredStagedCompletionHandoff: Boolean = false,
    val useIsolatedFileOutputReady: Boolean = false,
    val useRegisteredFileErrorHandoff: Boolean = false,
    val useRegisteredFileCompletionHandoff: Boolean = false,
    val useBoundedFileCounters: Boolean = false,
    val useSynchronousDenseSideStorage: Boolean = false,
    val useExplicitBlockRamDenseSideStorage: Boolean = false,
    val useRegisteredChildErrorHandoff: Boolean = false,
    val useSynchronousReconstructedBuffer: Boolean = false,
    val useExplicitBlockRamReconstructedBuffer: Boolean = false,
    val useExplicitBlockRamEntropyByteStorage: Boolean = false,
    val useExplicitBlockRamEntropySymbolStorage: Boolean = false,
    val useParallelReconstructedBufferReads: Boolean = false,
    val useDualPortReconstructedBufferReads: Boolean = false,
    val useBinary32Arithmetic: Boolean = false
) extends Module {
  protected def expediteBinary32Prediction: Boolean = false
  protected def requirePortableNativeDecode: Boolean = false
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 &&
    (useParentTableCodebookConverter ||
      maxCodeBits >= math.max(1, maxCodeEntries - 1)))
  require(maxStagedBytes >= 1)
  require(maxCompressedBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))


  private val compressedCounterBits =
    if (useBoundedFileCounters) log2Ceil(maxCompressedBytes + 1) else 64
  private val maxConfigBytes =
    32 + (log2Ceil(maxSamples + 1) + 7) / 8
  private val maxFileBytes =
    16 + 8 + maxCompressedBytes + maxConfigBytes
  private val outputCounterBits =
    if (useBoundedFileCounters) log2Ceil(maxFileBytes + 1) else 64
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Sz3SampleToStagedConfig(maxSamples)))
    val in = Flipped(Decoupled(
      new SampleBeat(1, Sz3IntConstants.SampleBits)))

    val zstdRequest = Decoupled(
      new Sz3StagedFrameInfo(maxSamples, maxStagedBytes))
    val zstdInput = Decoupled(new ByteBeat(1))
    val zstdAbort = Valid(UInt(16.W))
    val zstdResponse = Flipped(Decoupled(
      new Sz3ExternalZstdCompletion(
        maxStagedBytes, maxCompressedBytes)))
    val zstdOutput = Flipped(Decoupled(new ByteBeat(1)))

    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  val staged = withReset(childReset) {
    Module(new Sz3SampleToStagedCompressor(
      maxSamples,
      maxCodeEntries,
      maxCodeBits,
      maxStagedBytes,
      useIterativeHuffmanBuilder = useIterativeHuffmanBuilder,
      usePipelinedSparseHistogram = usePipelinedSparseHistogram,
      useParentTableCodebookConverter = useParentTableCodebookConverter,
      useEagerCaptureDenseSideReader = useEagerCaptureDenseSideReader,
      useIterativeQuantizer = useIterativeQuantizer,
      useRegisteredVisitHandoff = useRegisteredVisitHandoff,
      useTrustedCodebookHandoff = useTrustedCodebookHandoff,
      useRegisteredDenseSideHandoff = useRegisteredDenseSideHandoff,
      useRegisteredDenseSidePrevalidation =
        useRegisteredDenseSidePrevalidation,
      useSynchronousDenseSideStorage =
        useSynchronousDenseSideStorage,
      useExplicitBlockRamDenseSideStorage =
        useExplicitBlockRamDenseSideStorage,
      useRegisteredDenseIndexHandoff = useRegisteredDenseIndexHandoff,
      useTrustedTreeSerialization = useTrustedTreeSerialization,
      useEarlySuccessResultPreparation =
        useEarlySuccessResultPreparation,
      useRegisteredEntropyReplayHandoff =
        useRegisteredEntropyReplayHandoff,
      useRegisteredStorageMetadataHandoff =
        useRegisteredStorageMetadataHandoff,
      useRegisteredEntropyTreeHandoff =
        useRegisteredEntropyTreeHandoff,
      useRegisteredStagedOutputHandoff =
        useRegisteredStagedOutputHandoff,
      useIsolatedStagedOutputReady =
        useIsolatedStagedOutputReady,
      useRegisteredChildErrorHandoff =
        useRegisteredChildErrorHandoff,
      useSynchronousReconstructedBuffer =
        useSynchronousReconstructedBuffer,
      useRegisteredStagedCompletionHandoff =
        useRegisteredStagedCompletionHandoff,
      useExplicitBlockRamReconstructedBuffer =
        useExplicitBlockRamReconstructedBuffer,
      useExplicitBlockRamEntropyByteStorage =
        useExplicitBlockRamEntropyByteStorage,
      useExplicitBlockRamEntropySymbolStorage =
        useExplicitBlockRamEntropySymbolStorage,
      useParallelReconstructedBufferReads =
        useParallelReconstructedBufferReads,
      useDualPortReconstructedBufferReads =
        useDualPortReconstructedBufferReads,
      useBinary32Arithmetic =
        useBinary32Arithmetic
    ) {
      override def desiredName: String = "Sz3SampleToStagedCompressor"
      override protected def expediteBinary32Prediction: Boolean =
        Sz3SampleToExternalFileCompressor.this.expediteBinary32Prediction
      override protected def requirePortableNativeDecode: Boolean =
        Sz3SampleToExternalFileCompressor.this.requirePortableNativeDecode
    })
  }
  val fileWriter = withReset(childReset) {
    Module(new Sz3ExternalFileWriter(
      maxSamples,
      maxStagedBytes,
      maxCompressedBytes
    ))
  }
  val serializedErrorBound = Wire(UInt(64.W))
  val runtimeErrorBound = Wire(UInt(32.W))
  if (useBinary32Arithmetic) {
    val encoder = Module(new PositiveBinary32ToBinary64Exact)
    encoder.io.in := runtimeErrorBound
    serializedErrorBound := encoder.io.out
  } else {
    val encoder = Module(new PositiveUInt32ToBinary64)
    encoder.io.in := runtimeErrorBound
    serializedErrorBound := encoder.io.out
  }

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val requestAcceptedReg = RegInit(false.B)
  val stagedResultSeenReg = RegInit(false.B)
  val fileStartedReg = RegInit(false.B)
  val drainingZstdReg = RegInit(false.B)
  val configReg = Reg(new Sz3SampleToStagedConfig(maxSamples))
  val stagedInfoReg =
    Reg(new Sz3StagedFrameInfo(maxSamples, maxStagedBytes))
  runtimeErrorBound := configReg.absErrorBound
  val stagedResultReg = Reg(new FrameResult(1))
  val expectedCompressedReg =
    RegInit(0.U(log2Ceil(maxCompressedBytes + 1).W))
  val compressedInputReg = RegInit(0.U(compressedCounterBits.W))
  val outputBytesReg = RegInit(0.U(outputCounterBits.W))
  val fileCompletionValidReg = RegInit(false.B)
  val fileCompletionItemsReg = Reg(UInt(64.W))
  val fileCompletionBytesReg = Reg(UInt(outputCounterBits.W))
  val pendingStatusReg = RegInit(StreamStatus.ProtocolViolation)
  val resultReg = Reg(new FrameResult(1))

  def publishResult(
      status: StreamStatus.Type,
      inputItems: UInt,
      outputBytes: UInt
  ): Unit = {
    pipelineResetReg := true.B
    activeReg := false.B
    requestAcceptedReg := false.B
    stagedResultSeenReg := false.B
    fileStartedReg := false.B
    drainingZstdReg := false.B
    resultReg.frameId := configReg.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItems
    resultReg.outputItems(0) := outputBytes
    resultReg.outputBytes(0) := outputBytes
    resultReg.blockCount := 0.U
    resultValidReg := true.B
  }

  val canStart = !activeReg && !resultValidReg
  staged.io.cfg.valid := io.cfg.valid && canStart
  staged.io.cfg.bits := io.cfg.bits
  io.cfg.ready := canStart && staged.io.cfg.ready

  staged.io.in.valid := activeReg && io.in.valid
  staged.io.in.bits := io.in.bits
  io.in.ready := activeReg && staged.io.in.ready

  io.zstdRequest.valid := activeReg && staged.io.info.valid
  io.zstdRequest.bits := staged.io.info.bits
  staged.io.info.ready := activeReg && io.zstdRequest.ready

  io.zstdInput.valid := activeReg && staged.io.out.valid
  io.zstdInput.bits := staged.io.out.bits
  staged.io.out.ready := activeReg && io.zstdInput.ready

  staged.io.result.ready :=
    activeReg && !stagedResultSeenReg && !resultValidReg

  val savedConfig = Wire(new Sz3SavedConfig1D(maxSamples))
  savedConfig.frameId := configReg.frameId
  savedConfig.sampleCount := configReg.sampleCount
  savedConfig.compressionAlgorithm :=
    Sz3LocalSavedConfigConstants.CompressionAlgorithmInterpolation.U
  savedConfig.errorBoundMode :=
    Sz3LocalSavedConfigConstants.ErrorBoundModeAbsolute.U
  savedConfig.absoluteErrorBoundBits := serializedErrorBound
  savedConfig.lorenzo := true.B
  savedConfig.lorenzo2 := false.B
  savedConfig.regression := true.B
  savedConfig.regression2 := false.B
  savedConfig.openmp := false.B
  savedConfig.dataType :=
    Sz3LocalSavedConfigConstants.DataTypeFloat.U
  savedConfig.quantbinCount := 65536.U
  savedConfig.blockSize := 128.U
  savedConfig.predictionDimension :=
    Sz3LocalSavedConfigConstants.DimensionCount.U

  val responseDescriptor = io.zstdResponse.bits.descriptor
  val responseFailed =
    io.zstdResponse.bits.status =/= StreamStatus.Success
  val responseMismatch =
    responseDescriptor.frameId =/= configReg.frameId ||
      responseDescriptor.frameId =/= stagedInfoReg.frameId ||
      responseDescriptor.stagedByteCount =/=
        stagedInfoReg.stagedByteCount ||
      responseDescriptor.compressedByteCount === 0.U ||
      responseDescriptor.compressedByteCount >
        maxCompressedBytes.U
  val responseEligible =
    activeReg && requestAcceptedReg && stagedResultSeenReg &&
      stagedResultReg.status === StreamStatus.Success &&
      !fileStartedReg && !drainingZstdReg
  val writerStart =
    responseEligible && io.zstdResponse.valid &&
      !responseFailed && !responseMismatch

  fileWriter.io.zstd.valid := writerStart
  fileWriter.io.zstd.bits := responseDescriptor
  fileWriter.io.savedConfig.valid := writerStart
  fileWriter.io.savedConfig.bits := savedConfig
  val writerPairReady =
    fileWriter.io.zstd.ready && fileWriter.io.savedConfig.ready
  io.zstdResponse.ready :=
    responseEligible &&
      Mux(responseFailed || responseMismatch, true.B, writerPairReady)

  fileWriter.io.compressed.valid :=
    fileStartedReg && io.zstdOutput.valid
  fileWriter.io.compressed.bits := io.zstdOutput.bits
  io.zstdOutput.ready := Mux(
    drainingZstdReg,
    true.B,
    fileStartedReg && fileWriter.io.compressed.ready
  )

  val fileOutput = Wire(Decoupled(new ByteBeat(1)))
  if (useIsolatedFileOutputReady) {
    // Two retained beats remove both consumer ready and final-envelope state
    // from the result-accounting cone without reducing steady-state rate.
    val outputHandoff = withReset(childReset) {
      Module(new ElasticBuffer(
        new ByteBeat(1), entries = 2, isolateReady = true))
    }
    outputHandoff.io.in.valid := fileStartedReg && fileWriter.io.out.valid
    outputHandoff.io.in.bits := fileWriter.io.out.bits
    fileWriter.io.out.ready := fileStartedReg && outputHandoff.io.in.ready
    fileOutput <> outputHandoff.io.out
  } else {
    fileOutput.valid := fileStartedReg && fileWriter.io.out.valid
    fileOutput.bits := fileWriter.io.out.bits
    fileWriter.io.out.ready := fileStartedReg && fileOutput.ready
  }
  io.out <> fileOutput

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  val compressedFire = io.zstdOutput.fire
  val nextCompressedInput =
    compressedInputReg +
      Mux(compressedFire, io.zstdOutput.bits.nBytes, 0.U)
  val outputFire = io.out.fire
  val nextOutputBytes =
    outputBytesReg + Mux(outputFire, io.out.bits.nBytes, 0.U)

  when(io.cfg.fire) {
    configReg := io.cfg.bits
    activeReg := true.B
    requestAcceptedReg := false.B
    stagedResultSeenReg := false.B
    fileStartedReg := false.B
    drainingZstdReg := false.B
    compressedInputReg := 0.U
    outputBytesReg := 0.U
    fileCompletionValidReg := false.B
  }

  when(io.zstdRequest.fire) {
    stagedInfoReg := io.zstdRequest.bits
    requestAcceptedReg := true.B
  }

  io.zstdAbort.valid :=
    staged.io.result.fire &&
      staged.io.result.bits.status =/= StreamStatus.Success &&
      requestAcceptedReg
  io.zstdAbort.bits := configReg.frameId
  when(staged.io.result.fire) {
    stagedResultReg := staged.io.result.bits
    stagedResultSeenReg := true.B
    when(staged.io.result.bits.status =/= StreamStatus.Success) {
      publishResult(
        staged.io.result.bits.status,
        staged.io.result.bits.inputItems,
        0.U
      )
    }
  }

  when(io.zstdResponse.fire) {
    when(responseFailed) {
      publishResult(
        io.zstdResponse.bits.status,
        stagedResultReg.inputItems,
        0.U
      )
    }.elsewhen(responseMismatch) {
      pendingStatusReg := StreamStatus.LengthMismatch
      expectedCompressedReg :=
        responseDescriptor.compressedByteCount
      compressedInputReg := 0.U
      when(responseDescriptor.compressedByteCount === 0.U) {
        publishResult(
          StreamStatus.LengthMismatch,
          stagedResultReg.inputItems,
          0.U
        )
      }.otherwise {
        drainingZstdReg := true.B
      }
    }.otherwise {
      expectedCompressedReg :=
        responseDescriptor.compressedByteCount
      compressedInputReg := 0.U
      fileStartedReg := true.B
    }
  }

  when(compressedFire) {
    compressedInputReg := nextCompressedInput
  }

  val drainMarkerInvalid =
    io.zstdOutput.bits.nBytes =/= 1.U ||
      io.zstdOutput.bits.frameStart =/=
        (compressedInputReg === 0.U) ||
      io.zstdOutput.bits.frameEnd =/=
        (nextCompressedInput === expectedCompressedReg)
  when(drainingZstdReg && compressedFire &&
      (io.zstdOutput.bits.frameEnd ||
        nextCompressedInput >= expectedCompressedReg)) {
    publishResult(
      Mux(drainMarkerInvalid,
        StreamStatus.ProtocolViolation, pendingStatusReg),
      stagedResultReg.inputItems,
      outputBytesReg
    )
  }

  when(outputFire) {
    outputBytesReg := nextOutputBytes
    when(io.out.bits.frameEnd) {
      if (useRegisteredFileCompletionHandoff) {
        fileStartedReg := false.B
        fileCompletionValidReg := true.B
        fileCompletionItemsReg := stagedResultReg.inputItems
        fileCompletionBytesReg := nextOutputBytes
      } else {
        publishResult(
          StreamStatus.Success,
          stagedResultReg.inputItems,
          nextOutputBytes
        )
      }
    }
  }

  if (useRegisteredFileCompletionHandoff) {
    when(activeReg && fileCompletionValidReg) {
      publishResult(
        StreamStatus.Success,
        fileCompletionItemsReg,
        fileCompletionBytesReg
      )
    }
  }

  val fileWriterError = Wire(Valid(StreamStatus()))
  if (useRegisteredFileErrorHandoff) {
    val errorValidReg = RegInit(false.B)
    val errorStatusReg = RegInit(StreamStatus.InternalError)
    errorValidReg := false.B
    when(activeReg && fileWriter.io.error.valid) {
      errorValidReg := true.B
      errorStatusReg := fileWriter.io.error.bits
    }
    fileWriterError.valid := errorValidReg
    fileWriterError.bits := errorStatusReg
  } else {
    fileWriterError := fileWriter.io.error
  }

  when(activeReg && fileWriterError.valid) {
    pendingStatusReg := fileWriterError.bits
    fileStartedReg := false.B
    pipelineResetReg := true.B
    when(nextCompressedInput >= expectedCompressedReg) {
      publishResult(
        fileWriterError.bits,
        stagedResultReg.inputItems,
        outputBytesReg
      )
    }.otherwise {
      drainingZstdReg := true.B
    }
  }
}

/**
  * Complete SZ3-file-to-signed-int32 controller around external Zstd.
  *
  * The outer file parser supplies an exact compressed transaction to the
  * replaceable engine. The returned staged extent must repeat the parsed
  * descriptor. Before reconstruction starts, the staged payload's sample count
  * and error bound are checked against the independently parsed saved config.
  */
class Sz3ExternalFileToSampleDecompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxEntropyBytes: Int = 128,
    val maxStagedBytes: Int = 8192,
    val maxCompressedBytes: Int = 8192,
    val moduleId: Int = 475,
    val useSynchronousReconstructedBuffer: Boolean = false,
    val usePipelinedReconstructor: Boolean = false,
    val useRegisteredVisitHandoff: Boolean = false,
    val useExplicitBlockRamReconstructedBuffer: Boolean = false,
    val useSharedInverseValueStore: Boolean = false,
    val usePrefetchedSharedInverseValueStore: Boolean = false,
    val useDualBankSharedInverseValueStore: Boolean = false,
    val useRegisteredTreeByteHandoff: Boolean = false,
    val useSynchronousStagedPayloadStorage: Boolean = false,
    val useIncrementalTreeValidation: Boolean = false,
    val useDirectTreeDecoder: Boolean = false,
    val useStreamingTreeParser: Boolean = false,
    val useRegisteredCollectionDecode: Boolean = false,
    val usePipelinedCollectionDecode: Boolean = false,
    val useSynchronousUnpredictableQueue: Boolean = false,
    val useExplicitBlockRamUnpredictableQueue: Boolean = false,
    val useRegisteredFileErrorHandoff: Boolean = false,
    val useRegisteredResultPreparation: Boolean = false,
    val useRegisteredDescriptorHandoff: Boolean = false,
    val useRegisteredDecodedDescriptorHandoff: Boolean = false,
    val useRegisteredTraversalErrorHandoff: Boolean = false,
    val useRegisteredStagedInfoValidation: Boolean = false,
    val useRegisteredConfigValidation: Boolean = false,
    val useBinary32Arithmetic: Boolean = false
) extends Module {
  protected def expediteBinary32Prediction: Boolean = false
  protected def binary32DisplacementSchedule: Sz3DisplacementSchedule = Sz3DisplacementSchedule.Serial
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  require(maxCodeBits >= 1 &&
    (useDirectTreeDecoder ||
      maxCodeBits >= math.max(1, maxCodeEntries - 1)))
  require(maxEntropyBytes >= 1)
  require(maxStagedBytes >= 102)
  require(maxCompressedBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val sampleBits = log2Ceil(maxSamples + 1)
  private val maxConfigBytes = 32 + (sampleBits + 7) / 8
  private val maxFileBytes =
    16 + 8 + maxCompressedBytes + maxConfigBytes
  private val fileCountBits = log2Ceil(maxFileBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Sz3FileReadConfig(maxFileBytes)))
    val in = Flipped(Decoupled(new ByteBeat(1)))

    val zstdRequest = Decoupled(new Sz3ExternalZstdDescriptor(
      maxStagedBytes, maxCompressedBytes))
    val zstdInput = Decoupled(new ByteBeat(1))
    val zstdAbort = Valid(UInt(16.W))
    val zstdResponse = Flipped(Decoupled(
      new Sz3ExternalZstdCompletion(
        maxStagedBytes, maxCompressedBytes)))
    val zstdOutput = Flipped(Decoupled(new ByteBeat(1)))

    val out = Decoupled(
      new SampleBeat(1, Sz3IntConstants.SampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  val fileReader = withReset(childReset) {
    Module(new Sz3ExternalFileReader(
      maxSamples,
      maxStagedBytes,
      maxCompressedBytes,
      useRegisteredConfigValidation = useRegisteredConfigValidation
    ))
  }
  val staged = withReset(childReset) {
    Module(new Sz3StagedToSampleDecompressor(
      maxSamples,
      maxCodeEntries,
      maxCodeBits,
      maxEntropyBytes,
      maxStagedBytes,
      useSynchronousReconstructedBuffer =
        useSynchronousReconstructedBuffer,
      usePipelinedReconstructor =
        usePipelinedReconstructor,
      useRegisteredVisitHandoff =
        useRegisteredVisitHandoff,
      useExplicitBlockRamReconstructedBuffer =
        useExplicitBlockRamReconstructedBuffer,
      useSharedInverseValueStore =
        useSharedInverseValueStore,
      usePrefetchedSharedInverseValueStore =
        usePrefetchedSharedInverseValueStore,
      useDualBankSharedInverseValueStore =
        useDualBankSharedInverseValueStore,
      useRegisteredTreeByteHandoff =
        useRegisteredTreeByteHandoff,
      useSynchronousStagedPayloadStorage =
        useSynchronousStagedPayloadStorage,
      useIncrementalTreeValidation =
        useIncrementalTreeValidation,
      useDirectTreeDecoder =
        useDirectTreeDecoder,
      useStreamingTreeParser =
        useStreamingTreeParser,
      useRegisteredCollectionDecode =
        useRegisteredCollectionDecode,
      usePipelinedCollectionDecode =
        usePipelinedCollectionDecode,
      useSynchronousUnpredictableQueue =
        useSynchronousUnpredictableQueue,
      useExplicitBlockRamUnpredictableQueue =
        useExplicitBlockRamUnpredictableQueue,
      useRegisteredDescriptorHandoff =
        useRegisteredDescriptorHandoff,
      useRegisteredDecodedDescriptorHandoff =
        useRegisteredDecodedDescriptorHandoff,
      useRegisteredTraversalErrorHandoff =
        useRegisteredTraversalErrorHandoff,
      useBinary32Arithmetic =
        useBinary32Arithmetic
    ) {
      override def desiredName: String = "Sz3StagedToSampleDecompressor"
      override protected def expediteBinary32Prediction: Boolean =
        Sz3ExternalFileToSampleDecompressor.this.expediteBinary32Prediction
      override protected def binary32DisplacementSchedule: Sz3DisplacementSchedule =
        Sz3ExternalFileToSampleDecompressor.this.binary32DisplacementSchedule
    })
  }
  val serializedStagedErrorBound = Wire(UInt(64.W))
  val serializedStagedErrorBoundValid = Wire(Bool())
  if (useBinary32Arithmetic) {
    val encoder = Module(new PositiveBinary32ToBinary64Exact)
    encoder.io.in := staged.io.info.bits.absErrorBound
    serializedStagedErrorBound := encoder.io.out
    serializedStagedErrorBoundValid := encoder.io.valid
  } else {
    val encoder = Module(new PositiveUInt32ToBinary64)
    encoder.io.in := staged.io.info.bits.absErrorBound
    serializedStagedErrorBound := encoder.io.out
    serializedStagedErrorBoundValid := encoder.io.valid
  }

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val requestAcceptedReg = RegInit(false.B)
  val savedConfigValidReg = RegInit(false.B)
  val completionValidReg = RegInit(false.B)
  val stagedConfiguredReg = RegInit(false.B)
  val drainingFileReg = RegInit(false.B)
  val drainingZstdReg = RegInit(false.B)
  val configReg = Reg(new Sz3FileReadConfig(maxFileBytes))
  val requestReg = Reg(new Sz3ExternalZstdDescriptor(
    maxStagedBytes, maxCompressedBytes))
  val completionReg = Reg(new Sz3ExternalZstdCompletion(
    maxStagedBytes, maxCompressedBytes))
  val savedConfigReg = Reg(new Sz3SavedConfig1D(maxSamples))
  val expectedDrainStagedReg =
    RegInit(0.U(log2Ceil(maxStagedBytes + 1).W))
  val fileInputBytesReg = RegInit(0.U(fileCountBits.W))
  val stagedDrainBytesReg = RegInit(0.U(log2Ceil(maxStagedBytes + 1).W))
  val outputItemsReg = RegInit(0.U(sampleBits.W))
  val pendingStatusReg = RegInit(StreamStatus.ProtocolViolation)
  val resultReg = Reg(new FrameResult(1))
  val pendingResultValidReg = RegInit(false.B)
  val pendingResultStatusReg = Reg(StreamStatus())
  // These two flops are an intentional timing/semantic boundary. Retiming them
  // backward recreates a file-parser-to-result control cone across the complete
  // controller, so keep the one-cycle completion token explicit in RTL.
  dontTouch(pendingResultValidReg)
  dontTouch(pendingResultStatusReg)

  def publishResult(
      status: StreamStatus.Type,
      outputItems: UInt
  ): Unit = {
    pipelineResetReg := true.B
    activeReg := false.B
    requestAcceptedReg := false.B
    savedConfigValidReg := false.B
    completionValidReg := false.B
    stagedConfiguredReg := false.B
    drainingFileReg := false.B
    drainingZstdReg := false.B
    if (useRegisteredResultPreparation) {
      pendingResultStatusReg := status
      pendingResultValidReg := true.B
    } else {
      resultReg.frameId := configReg.frameId
      resultReg.status := status
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := fileInputBytesReg + io.in.fire.asUInt
      resultReg.outputItems(0) := outputItems
      resultReg.outputBytes(0) := outputItems << 2
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  val canStart = !activeReg && !resultValidReg && !pendingResultValidReg
  fileReader.io.cfg.valid := io.cfg.valid && canStart
  fileReader.io.cfg.bits := io.cfg.bits
  io.cfg.ready := canStart && fileReader.io.cfg.ready

  fileReader.io.in.valid :=
    activeReg && !drainingFileReg && io.in.valid
  fileReader.io.in.bits := io.in.bits
  io.in.ready := activeReg &&
    Mux(drainingFileReg, true.B, fileReader.io.in.ready)

  io.zstdRequest.valid :=
    activeReg && !requestAcceptedReg && fileReader.io.zstd.valid
  io.zstdRequest.bits := fileReader.io.zstd.bits
  fileReader.io.zstd.ready :=
    activeReg && !requestAcceptedReg && io.zstdRequest.ready

  io.zstdInput.valid :=
    activeReg && !drainingFileReg && fileReader.io.compressed.valid
  io.zstdInput.bits := fileReader.io.compressed.bits
  fileReader.io.compressed.ready :=
    activeReg && !drainingFileReg && io.zstdInput.ready

  fileReader.io.savedConfig.ready :=
    activeReg && !savedConfigValidReg && !drainingFileReg

  val completionDescriptor = io.zstdResponse.bits.descriptor
  val completionFailed =
    io.zstdResponse.bits.status =/= StreamStatus.Success
  val completionMismatch =
    completionDescriptor.frameId =/= requestReg.frameId ||
      completionDescriptor.stagedByteCount =/=
        requestReg.stagedByteCount ||
      completionDescriptor.compressedByteCount =/=
        requestReg.compressedByteCount
  val completionEligible =
    activeReg && requestAcceptedReg && !completionValidReg &&
      !stagedConfiguredReg && !drainingFileReg &&
      !drainingZstdReg
  io.zstdResponse.ready := completionEligible

  staged.io.cfg.valid :=
    activeReg && completionValidReg && savedConfigValidReg &&
      !stagedConfiguredReg
  staged.io.cfg.bits.frameId :=
    completionReg.descriptor.frameId
  staged.io.cfg.bits.stagedByteCount :=
    completionReg.descriptor.stagedByteCount

  staged.io.in.valid :=
    activeReg && stagedConfiguredReg && io.zstdOutput.valid
  staged.io.in.bits := io.zstdOutput.bits
  io.zstdOutput.ready := Mux(
    drainingZstdReg,
    true.B,
    activeReg && stagedConfiguredReg && staged.io.in.ready
  )

  val stagedInfoMismatch =
    staged.io.info.bits.frameId =/= savedConfigReg.frameId ||
      staged.io.info.bits.sampleCount =/=
        savedConfigReg.sampleCount ||
      !serializedStagedErrorBoundValid ||
      serializedStagedErrorBound =/=
        savedConfigReg.absoluteErrorBoundBits
  val stagedInfoError = Wire(Bool())
  if (useRegisteredStagedInfoValidation) {
    // The staged info port participates in the descriptor's atomic fanout.
    // Capture the independent footer comparison first, then either accept the
    // exact transaction or reject it before any traversal configuration fires.
    val validationValidReg = RegInit(false.B)
    val validationMismatchReg = RegInit(false.B)
    dontTouch(validationValidReg)
    dontTouch(validationMismatchReg)
    when(activeReg && stagedConfiguredReg && staged.io.info.valid &&
        !validationValidReg) {
      validationValidReg := true.B
      validationMismatchReg := stagedInfoMismatch
    }
    staged.io.info.ready := activeReg && stagedConfiguredReg &&
      validationValidReg && !validationMismatchReg
    stagedInfoError := activeReg && stagedConfiguredReg &&
      validationValidReg && validationMismatchReg
    when(staged.io.info.fire || stagedInfoError || io.cfg.fire) {
      validationValidReg := false.B
    }
  } else {
    staged.io.info.ready :=
      activeReg && stagedConfiguredReg && !stagedInfoMismatch
    stagedInfoError := staged.io.info.valid && stagedInfoMismatch
  }

  io.out.valid := activeReg && stagedConfiguredReg && staged.io.out.valid
  io.out.bits := staged.io.out.bits
  staged.io.out.ready :=
    activeReg && stagedConfiguredReg && io.out.ready
  staged.io.result.ready :=
    activeReg && stagedConfiguredReg && !resultValidReg

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }
  if (useRegisteredResultPreparation) {
    when(pendingResultValidReg && !resultValidReg) {
      resultReg.frameId := configReg.frameId
      resultReg.status := pendingResultStatusReg
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := fileInputBytesReg
      resultReg.outputItems(0) := outputItemsReg
      resultReg.outputBytes(0) := outputItemsReg << 2
      resultReg.blockCount := 0.U
      resultValidReg := true.B
      pendingResultValidReg := false.B
    }
  }

  val fileInputFire = io.in.fire
  val nextFileInput =
    fileInputBytesReg + fileInputFire.asUInt
  val zstdDrainFire =
    drainingZstdReg && io.zstdOutput.fire
  val nextStagedDrain =
    stagedDrainBytesReg +
      Mux(zstdDrainFire, io.zstdOutput.bits.nBytes, 0.U)
  val outputFire = io.out.fire
  val nextOutputItems =
    outputItemsReg + outputFire.asUInt

  when(io.cfg.fire) {
    configReg := io.cfg.bits
    activeReg := true.B
    requestAcceptedReg := false.B
    savedConfigValidReg := false.B
    completionValidReg := false.B
    stagedConfiguredReg := false.B
    drainingFileReg := false.B
    drainingZstdReg := false.B
    fileInputBytesReg := 0.U
    stagedDrainBytesReg := 0.U
    outputItemsReg := 0.U
  }

  when(fileInputFire) {
    fileInputBytesReg := nextFileInput
  }
  when(io.zstdRequest.fire) {
    requestReg := io.zstdRequest.bits
    requestAcceptedReg := true.B
  }
  when(fileReader.io.savedConfig.fire) {
    savedConfigReg := fileReader.io.savedConfig.bits
    savedConfigValidReg := true.B
  }

  when(io.zstdResponse.fire) {
    when(completionFailed || completionMismatch) {
      pendingStatusReg := Mux(
        completionFailed,
        io.zstdResponse.bits.status,
        StreamStatus.LengthMismatch
      )
      pipelineResetReg := true.B
      requestAcceptedReg := false.B
      savedConfigValidReg := false.B
      completionValidReg := false.B
      stagedConfiguredReg := false.B
      drainingFileReg := fileInputBytesReg < configReg.fileByteCount
      expectedDrainStagedReg :=
        completionDescriptor.stagedByteCount
      stagedDrainBytesReg := 0.U
      drainingZstdReg :=
        !completionFailed &&
          completionDescriptor.stagedByteCount =/= 0.U
      when(fileInputBytesReg >= configReg.fileByteCount &&
          (completionFailed ||
            completionDescriptor.stagedByteCount === 0.U)) {
        publishResult(
          Mux(completionFailed,
            io.zstdResponse.bits.status,
            StreamStatus.LengthMismatch),
          outputItemsReg
        )
      }
    }.otherwise {
      completionReg := io.zstdResponse.bits
      completionValidReg := true.B
    }
  }

  when(staged.io.cfg.fire) {
    completionValidReg := false.B
    stagedConfiguredReg := true.B
  }

  when(stagedInfoError) {
    publishResult(StreamStatus.ProtocolViolation, outputItemsReg)
  }

  when(outputFire) {
    outputItemsReg := nextOutputItems
  }

  when(staged.io.result.fire) {
    publishResult(
      staged.io.result.bits.status,
      staged.io.result.bits.outputItems(0)
    )
  }

  val fileReaderError = Wire(Valid(StreamStatus()))
  if (useRegisteredFileErrorHandoff) {
    val errorValidReg = RegInit(false.B)
    val errorStatusReg = RegInit(StreamStatus.MalformedStream)
    // Preserve the malformed-frame containment boundary during synthesis.
    // The reader reports the bad beat now; the parent aborts it next cycle.
    dontTouch(errorValidReg)
    dontTouch(errorStatusReg)
    errorValidReg := false.B
    when(activeReg && fileReader.io.error.valid) {
      errorValidReg := true.B
      errorStatusReg := fileReader.io.error.bits
    }
    fileReaderError.valid := errorValidReg
    fileReaderError.bits := errorStatusReg
  } else {
    fileReaderError := fileReader.io.error
  }

  io.zstdAbort.valid :=
    activeReg && requestAcceptedReg && fileReaderError.valid
  io.zstdAbort.bits := configReg.frameId
  when(activeReg && fileReaderError.valid) {
    pendingStatusReg := fileReaderError.bits
    pipelineResetReg := true.B
    requestAcceptedReg := false.B
    savedConfigValidReg := false.B
    completionValidReg := false.B
    stagedConfiguredReg := false.B
    drainingZstdReg := false.B
    when(fileInputBytesReg >= configReg.fileByteCount) {
      publishResult(fileReaderError.bits, outputItemsReg)
    }.otherwise {
      drainingFileReg := true.B
    }
  }

  when(zstdDrainFire) {
    stagedDrainBytesReg := nextStagedDrain
  }

  // While draining, input ready is unconditional. Keep this terminal test
  // independent of the deep file-parser ready path.
  val drainingFileInputFire = activeReg && drainingFileReg && io.in.valid
  val fileDrainDone = drainingFileInputFire &&
    fileInputBytesReg + 1.U >= configReg.fileByteCount
  val zstdDrainDone =
    drainingZstdReg && zstdDrainFire &&
      (io.zstdOutput.bits.frameEnd ||
        nextStagedDrain >= expectedDrainStagedReg)
  val allDrainsDone =
    (!drainingFileReg || fileDrainDone) &&
      (!drainingZstdReg || zstdDrainDone)
  when(activeReg && (drainingFileReg || drainingZstdReg) &&
      allDrainsDone) {
    publishResult(pendingStatusReg, outputItemsReg)
  }.otherwise {
    when(fileDrainDone) {
      drainingFileReg := false.B
    }
    when(zstdDrainDone) {
      drainingZstdReg := false.B
    }
  }
}

object EmitSz3SampleToExternalFileCompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3SampleToExternalFileCompressor(),
    Array("--target-dir", "build/sz3_sample_to_external_file")
  )
}

object EmitSz3ExternalFileToSampleDecompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ExternalFileToSampleDecompressor(),
    Array("--target-dir", "build/sz3_external_file_to_sample")
  )
}

/** Emits the full file inverse with the dual-bank traversal store selected. */
object EmitSz3ExternalFileToSampleDecompressorDualBankSharedValueStoreCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ExternalFileToSampleDecompressor(
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_external_file_to_sample_dual_bank_shared_value_store_candidate"
    )
  )
}

/** Emits the full file inverse with the registered staged-tree boundary. */
object EmitSz3ExternalFileToSampleDecompressorRegisteredTreeByteHandoffCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ExternalFileToSampleDecompressor(
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_external_file_to_sample_registered_tree_byte_handoff_candidate"
    )
  )
}

/** Emits the full file inverse with BRAM-eligible staged payload retention. */
object EmitSz3ExternalFileToSampleDecompressorSyncPayloadStorageCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ExternalFileToSampleDecompressor(
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_external_file_to_sample_sync_payload_storage_candidate"
    )
  )
}

/** Emits the full file inverse with incremental tree validation. */
object EmitSz3ExternalFileToSampleDecompressorIncrementalTreeValidationCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ExternalFileToSampleDecompressor(
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useIncrementalTreeValidation = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_external_file_to_sample_incremental_tree_validation_candidate"
    )
  )
}
