/*
 * ReMoZ | sz3 | Sz3StagedCodec
 *
 * Complete bounded signed-int32 sample-to-pre-Zstd SZ3 composition.
 * - Method: publishSuccess.
 */

package modularhwcomp.pipelines.sz3
import modularhwcomp.families.sz3.Sz3DisplacementSchedule

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  FixedInt32LittleEndianParser,
  FixedInt32LittleEndianSerializer,
  PositiveBinary32ToBinary64Exact,
  PositiveBinary64ToBinary32Exact,
  PositiveBinary64ToUInt32,
  PositiveUInt32ToBinary64
}
import modularhwcomp.families.sz3.{
  Sz3BoundedEntropyEncoder,
  Sz3DenseSideFrameReader,
  Sz3DenseSideFrameStoreSyncMem,
  Sz3DenseSideFrameWriter
}
import modularhwcomp.formats.sz3.{
  Sz3PreZstdPayloadWriter,
  Sz3StagedEntropyReader
}
import modularhwcomp.infrastructure.{ElasticBuffer, SynchronousScalarFifo}
import modularhwcomp.protocol._

/**
  * Complete bounded signed-int32 sample-to-pre-Zstd SZ3 composition.
  *
  * The forward traversal first materializes one canonical dense-index/side
  * record. That record is replayed through the reusable entropy middle and the
  * fixed-count little-endian side serializer. Generated tree and byte-count
  * metadata configure the existing exact staged writer. `info` is accepted
  * before the first staged byte, giving an external Zstd engine an exact input
  * extent without requiring header backfill.
  *
  * The entropy middle discovers a sorted sparse alphabet while retaining each
  * absolute quantization index. Predictable and unpredictable values can
  * therefore coexist even when their indices are numerically far apart; only
  * the configured distinct-symbol capacity bounds the frame.
  * Optional iterative Huffman, two-phase sparse-histogram, parent-table
  * codebook, eager dense/side capture, iterative quantizer, registered visit,
  * trusted codebook/tree serialization, dense/side, dense-index, and entropy
  * replay handoffs, family prevalidation, and early success-result preparation
  * propagate without changing the pre-Zstd layout; tests compare every byte
  * frame with baseline.
  */
class Sz3SampleToStagedCompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxStagedBytes: Int = 8192,
    val moduleId: Int = 472,
    val useIterativeHuffmanBuilder: Boolean = false,
    val usePipelinedSparseHistogram: Boolean = false,
    val useParentTableCodebookConverter: Boolean = false,
    val useEagerCaptureDenseSideReader: Boolean = false,
    val useIterativeQuantizer: Boolean = false,
    val useRegisteredVisitHandoff: Boolean = false,
    val useTrustedCodebookHandoff: Boolean = false,
    val useRegisteredDenseSideHandoff: Boolean = false,
    val useRegisteredDenseSidePrevalidation: Boolean = false,
    val useSynchronousDenseSideStorage: Boolean = false,
    val useExplicitBlockRamDenseSideStorage: Boolean = false,
    val useRegisteredDenseIndexHandoff: Boolean = false,
    val useTrustedTreeSerialization: Boolean = false,
    val useEarlySuccessResultPreparation: Boolean = false,
    val useRegisteredEntropyReplayHandoff: Boolean = false,
    val useRegisteredStorageMetadataHandoff: Boolean = false,
    val useRegisteredEntropyTreeHandoff: Boolean = false,
    val useRegisteredStagedOutputHandoff: Boolean = false,
    val useIsolatedStagedOutputReady: Boolean = false,
    val useSynchronousReconstructedBuffer: Boolean = false,
    val useExplicitBlockRamReconstructedBuffer: Boolean = false,
    val useRegisteredStagedCompletionHandoff: Boolean = false,
    val useExplicitBlockRamEntropyByteStorage: Boolean = false,
    val useExplicitBlockRamEntropySymbolStorage: Boolean = false,
    val useRegisteredChildErrorHandoff: Boolean = false,
    val useParallelReconstructedBufferReads: Boolean = false,
    val useDualPortReconstructedBufferReads: Boolean = false,
    val useBinary32Arithmetic: Boolean = false
) extends Module {
  // Build-time child binding only. Typed wrappers can opt in without widening
  // this legacy generic constructor or introducing global generator state.
  protected def expediteBinary32Prediction: Boolean = false
  protected def requirePortableNativeDecode: Boolean = false
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(
    maxCodeEntries >= 1 &&
      maxCodeEntries <= maxSamples &&
      maxCodeEntries <= 128)
  require(maxCodeBits >= 1 &&
    (useParentTableCodebookConverter ||
      maxCodeBits >= math.max(1, maxCodeEntries - 1)))
  require(moduleId >= 0 && moduleId < (1 << 16))
  require(
    !useExplicitBlockRamDenseSideStorage ||
      useSynchronousDenseSideStorage,
    "explicit dense/side block RAM requires synchronous dense/side storage")
  require(
    !useExplicitBlockRamReconstructedBuffer ||
      useSynchronousReconstructedBuffer,
    "explicit reconstructed-value BRAM requires synchronous storage")
  require(
    !useIsolatedStagedOutputReady ||
      useRegisteredStagedOutputHandoff,
    "isolated staged-output ready requires the registered handoff")
  require(
    !useParallelReconstructedBufferReads ||
      useSynchronousReconstructedBuffer,
    "parallel reconstructed-value reads require synchronous storage")
  require(
    !useDualPortReconstructedBufferReads ||
      useExplicitBlockRamReconstructedBuffer,
    "dual-port reconstructed-value reads require explicit storage")

  private val maxEntropyBits = maxSamples * maxCodeBits
  private val maxEntropyBytes = (maxEntropyBits + 7) / 8
  private val maxTreeBytes = 13 + 7 * (2 * maxCodeEntries - 1)
  private val treeByteCountBits = log2Ceil(maxTreeBytes + 1)
  private val maximumProducedBytes =
    65 + 4 * maxSamples + maxTreeBytes + 16 + maxEntropyBytes
  require(maxStagedBytes >= maximumProducedBytes)

  private val stagedCountBits = log2Ceil(maxStagedBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Sz3SampleToStagedConfig(maxSamples)))
    val in = Flipped(Decoupled(
      new SampleBeat(1, Sz3IntConstants.SampleBits)))
    val info = Decoupled(
      new Sz3StagedFrameInfo(maxSamples, maxStagedBytes))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  val traversal = withReset(childReset) {
    Module(new Sz3TraversalCompressor(
      maxSamples,
      useIterativeQuantizer = useIterativeQuantizer,
      useRegisteredVisitHandoff = useRegisteredVisitHandoff,
      useSynchronousReconstructedBuffer =
        useSynchronousReconstructedBuffer,
      useExplicitBlockRamReconstructedBuffer =
        useExplicitBlockRamReconstructedBuffer,
      useParallelReconstructedBufferReads =
        useParallelReconstructedBufferReads,
      useDualPortReconstructedBufferReads =
        useDualPortReconstructedBufferReads,
      useBinary32Arithmetic = useBinary32Arithmetic,
      expediteExactPredictionScale = expediteBinary32Prediction,
      portableNativeDecode = requirePortableNativeDecode,
      maxPredictableIndices =
        (if (useBinary32Arithmetic) maxCodeEntries - 1 else 0)
    ))
  }
  val entropy = withReset(childReset) {
    Module(new Sz3BoundedEntropyEncoder(
      maxSamples,
      maxCodeEntries,
      maxCodeBits,
      useIterativeHuffmanBuilder = useIterativeHuffmanBuilder,
      usePipelinedSparseHistogram = usePipelinedSparseHistogram,
      useParentTableCodebookConverter = useParentTableCodebookConverter,
      useEagerCaptureDenseSideReader = useEagerCaptureDenseSideReader,
      useTrustedCodebookHandoff = useTrustedCodebookHandoff,
      useRegisteredReplayHandoff = useRegisteredEntropyReplayHandoff,
      useRegisteredTreeHandoff = useRegisteredEntropyTreeHandoff,
      useExplicitBlockRamByteStorage =
        useExplicitBlockRamEntropyByteStorage,
      useExplicitBlockRamSymbolReplayStorage =
        useExplicitBlockRamEntropySymbolStorage
    ))
  }
  val sideSerializer = withReset(childReset) {
    Module(new FixedInt32LittleEndianSerializer(maxSamples))
  }
  val stagedWriter = withReset(childReset) {
    Module(new Sz3PreZstdPayloadWriter(
      maxSamples,
      maxCodeEntries,
      maxEntropyBytes,
      validateTreeRecord = !useTrustedTreeSerialization
    ))
  }

  // Family-facing storage wires allow the correctness record path and the
  // addressed-memory production path to remain selectable under one contract.
  val storageConfig = Wire(Decoupled(
    new Sz3TraversalCodecConfig(maxSamples)))
  val storageIndexIn = Wire(Decoupled(new Sz3QuantizationIndex))
  val storageUnpredictableIn =
    Wire(Decoupled(new Sz3UnpredictableValue))
  val storedMetadata = Wire(Decoupled(
    new Sz3DenseSideFrameMetadata(maxSamples)))
  val storedIndex = Wire(Decoupled(new Sz3QuantizationIndex))
  val storedUnpredictable =
    Wire(Decoupled(new Sz3UnpredictableValue))
  val storageError = Wire(Valid(StreamStatus()))

  storageIndexIn <> traversal.io.index
  storageUnpredictableIn <> traversal.io.unpredictable
  if (useSynchronousDenseSideStorage) {
    val storage = withReset(childReset) {
      Module(new Sz3DenseSideFrameStoreSyncMem(
        maxSamples,
        useExplicitBlockRam = useExplicitBlockRamDenseSideStorage
      ))
    }
    storage.io.cfg <> storageConfig
    storage.io.index <> storageIndexIn
    storage.io.unpredictable <> storageUnpredictableIn
    storedMetadata <> storage.io.metadata
    storedIndex <> storage.io.indexOut
    storedUnpredictable <> storage.io.unpredictableOut
    storageError := storage.io.error
  } else {
    val storageWriter = withReset(childReset) {
      Module(new Sz3DenseSideFrameWriter(maxSamples))
    }
    val storageReader = withReset(childReset) {
      Module(new Sz3DenseSideFrameReader(
        maxSamples,
        useRegisteredPrevalidationCapture =
          useRegisteredDenseSidePrevalidation
      ))
    }
    storageWriter.io.cfg <> storageConfig
    storageWriter.io.index <> storageIndexIn
    storageWriter.io.unpredictable <> storageUnpredictableIn
    if (useRegisteredDenseSideHandoff) {
      // Retain the atomic register-backed timing candidate as the correctness
      // baseline while the production path above removes this wide record.
      val storageHandoff = withReset(childReset) {
        Module(new ElasticBuffer(
          new DenseSideStoredFrame(
            Sz3IntConstants.QuantIndexBits,
            Sz3IntConstants.SampleBits,
            maxSamples,
            maxSamples,
            frameIdBits = 16,
            metadataBits = 32
          ),
          entries = 1
        ))
      }
      storageHandoff.io.in <> storageWriter.io.out
      storageReader.io.in <> storageHandoff.io.out
    } else {
      storageWriter.io.out <> storageReader.io.in
    }
    storedMetadata <> storageReader.io.metadata
    storedIndex <> storageReader.io.index
    storedUnpredictable <> storageReader.io.unpredictable
    storageError.valid :=
      storageWriter.io.error.valid || storageReader.io.error.valid
    storageError.bits := Mux(
      storageWriter.io.error.valid,
      storageWriter.io.error.bits,
      storageReader.io.error.bits
    )
  }
  if (useRegisteredDenseIndexHandoff) {
    // This small-payload register cuts the measured dense-position replay path
    // into the entropy input without duplicating another complete frame.
    val denseIndexHandoff = withReset(childReset) {
      Module(new ElasticBuffer(new Sz3QuantizationIndex, entries = 1))
    }
    denseIndexHandoff.io.in <> storedIndex
    entropy.io.in <> denseIndexHandoff.io.out
  } else {
    storedIndex <> entropy.io.in
  }

  sideSerializer.io.in.valid := storedUnpredictable.valid
  sideSerializer.io.in.bits := storedUnpredictable.bits.value
  storedUnpredictable.ready := sideSerializer.io.in.ready

  stagedWriter.io.unpredictable <> sideSerializer.io.out
  stagedWriter.io.entropy <> entropy.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg =
    Reg(new Sz3SampleToStagedConfig(maxSamples))
  val metadataAcceptedReg = RegInit(false.B)
  val unpredictableCountReg =
    RegInit(0.U(log2Ceil(maxSamples + 1).W))
  val traversalDoneReg = RegInit(false.B)
  val treeValidReg = RegInit(false.B)
  val treeReg = Reg(new Sz3HuffmanTreeMetadata(
    maxSamples,
    maxCodeEntries
  ))
  val entropyInfoValidReg = RegInit(false.B)
  val entropyInfoReg = Reg(new EntropyByteFrameInfo(
    maxEntropyBits
  ))
  val frameInfoPublishedReg = RegInit(false.B)
  val stagedCountReg = RegInit(0.U(stagedCountBits.W))
  val inputItemsReg = RegInit(0.U(64.W))
  val outputBytesReg = RegInit(0.U(64.W))
  val outputCompletionValidReg = RegInit(false.B)
  val outputCompletionCountReg = Reg(UInt(64.W))
  val outputCompletionTraversalDoneReg = Reg(Bool())
  val resultReg = Reg(new FrameResult(1))
  outputCompletionValidReg := false.B

  val incomingBinary32BoundValid =
    !io.cfg.bits.absErrorBound(31) &&
      io.cfg.bits.absErrorBound(30, 23) =/= 255.U &&
      io.cfg.bits.absErrorBound(30, 0).orR
  val cfgInvalid =
    io.cfg.bits.sampleCount === 0.U ||
      io.cfg.bits.sampleCount > maxSamples.U ||
      (if (useBinary32Arithmetic)
        !incomingBinary32BoundValid
      else
        io.cfg.bits.absErrorBound === 0.U)
  val cfgPairReady =
    traversal.io.cfg.ready && storageConfig.ready
  val canStart = !activeReg && !resultValidReg
  val validStart = io.cfg.valid && canStart && !cfgInvalid

  io.cfg.ready :=
    canStart && Mux(cfgInvalid, true.B, cfgPairReady)
  traversal.io.cfg.valid :=
    validStart && storageConfig.ready
  traversal.io.cfg.bits.frameId := io.cfg.bits.frameId
  traversal.io.cfg.bits.sampleCount := io.cfg.bits.sampleCount
  traversal.io.cfg.bits.absErrorBound := io.cfg.bits.absErrorBound
  storageConfig.valid :=
    validStart && traversal.io.cfg.ready
  storageConfig.bits.frameId := io.cfg.bits.frameId
  storageConfig.bits.sampleCount := io.cfg.bits.sampleCount
  storageConfig.bits.absErrorBound := io.cfg.bits.absErrorBound

  traversal.io.in.valid := activeReg && io.in.valid
  traversal.io.in.bits := io.in.bits
  io.in.ready := activeReg && traversal.io.in.ready

  val metadataInvalidAtReader =
    storedMetadata.bits.codecConfig.frameId =/= configReg.frameId ||
      storedMetadata.bits.codecConfig.sampleCount =/=
        configReg.sampleCount ||
      storedMetadata.bits.codecConfig.absErrorBound =/=
        configReg.absErrorBound
  val storageMetadata =
    Wire(Decoupled(new Sz3DenseSideFrameMetadata(maxSamples)))
  val metadataCaptureError = Wire(Bool())
  if (useRegisteredStorageMetadataHandoff) {
    // Validate against the active command before capture. Only a proven
    // record enters this narrow queue, so downstream configuration fanout
    // starts at a register while malformed metadata still errors immediately.
    val metadataHandoff = withReset(childReset) {
      Module(new ElasticBuffer(
        new Sz3DenseSideFrameMetadata(maxSamples), entries = 1))
    }
    metadataHandoff.io.in.valid :=
      storedMetadata.valid && !metadataInvalidAtReader
    metadataHandoff.io.in.bits := storedMetadata.bits
    storedMetadata.ready := Mux(
      metadataInvalidAtReader, true.B, metadataHandoff.io.in.ready)
    metadataCaptureError :=
      storedMetadata.fire && metadataInvalidAtReader
    storageMetadata <> metadataHandoff.io.out
  } else {
    storageMetadata <> storedMetadata
    metadataCaptureError := false.B
  }
  val metadataInvalid = if (useRegisteredStorageMetadataHandoff) {
    false.B
  } else {
    storageMetadata.bits.codecConfig.frameId =/= configReg.frameId ||
      storageMetadata.bits.codecConfig.sampleCount =/=
        configReg.sampleCount ||
      storageMetadata.bits.codecConfig.absErrorBound =/=
        configReg.absErrorBound
  }
  val metadataPairReady =
    entropy.io.cfg.ready && sideSerializer.io.cfg.ready
  val validMetadata =
    storageMetadata.valid && !metadataInvalid
  entropy.io.cfg.valid :=
    validMetadata && sideSerializer.io.cfg.ready
  entropy.io.cfg.bits.frameId :=
    storageMetadata.bits.codecConfig.frameId
  entropy.io.cfg.bits.symbolCount :=
    storageMetadata.bits.codecConfig.sampleCount
  sideSerializer.io.cfg.valid :=
    validMetadata && entropy.io.cfg.ready
  sideSerializer.io.cfg.bits.frameId :=
    storageMetadata.bits.codecConfig.frameId
  sideSerializer.io.cfg.bits.itemCount :=
    storageMetadata.bits.unpredictableCount
  storageMetadata.ready :=
    Mux(metadataInvalid, true.B, metadataPairReady)
  val metadataError =
    metadataCaptureError ||
      (storageMetadata.fire && metadataInvalid)

  entropy.io.tree.ready := !treeValidReg
  entropy.io.info.ready := !entropyInfoValidReg
  when(entropy.io.tree.fire) {
    treeReg := entropy.io.tree.bits
    treeValidReg := true.B
  }
  when(entropy.io.info.fire) {
    entropyInfoReg := entropy.io.info.bits
    entropyInfoValidReg := true.B
  }

  val derivedTreeBytes =
    13.U(treeByteCountBits.W) +
      7.U(treeByteCountBits.W) * treeReg.nodeCount
  val derivedStagedCountWide =
    65.U(64.W) +
      (unpredictableCountReg.pad(64) << 2) +
      derivedTreeBytes.pad(64) +
      16.U +
      entropyInfoReg.byteCount.pad(64)
  val derivedStagedCount =
    derivedStagedCountWide(stagedCountBits - 1, 0)
  val stagedCapacityError =
    activeReg && metadataAcceptedReg &&
      treeValidReg && entropyInfoValidReg &&
      derivedStagedCountWide > maxStagedBytes.U

  io.info.valid :=
    activeReg && metadataAcceptedReg &&
      treeValidReg && entropyInfoValidReg &&
      !frameInfoPublishedReg && !stagedCapacityError
  io.info.bits.frameId := configReg.frameId
  io.info.bits.sampleCount := configReg.sampleCount
  io.info.bits.stagedByteCount := derivedStagedCount

  val stagedPairValid =
    activeReg && frameInfoPublishedReg &&
      treeValidReg && entropyInfoValidReg
  stagedWriter.io.cfg.valid := stagedPairValid
  stagedWriter.io.cfg.bits.frameId := configReg.frameId
  stagedWriter.io.cfg.bits.sampleCount := configReg.sampleCount
  stagedWriter.io.cfg.bits.blockSize := 32.U
  stagedWriter.io.cfg.bits.interpolationId := 0.U
  stagedWriter.io.cfg.bits.traversalDirection := 0.U
  stagedWriter.io.cfg.bits.anchorStride := 4096.U
  stagedWriter.io.cfg.bits.ebAlphaBits :=
    "h3ff0000000000000".U
  stagedWriter.io.cfg.bits.ebBetaBits :=
    "h3ff0000000000000".U
  if (useBinary32Arithmetic) {
    val errorBoundEncoder = Module(new PositiveBinary32ToBinary64Exact)
    errorBoundEncoder.io.in := configReg.absErrorBound
    stagedWriter.io.cfg.bits.errorBoundBits := errorBoundEncoder.io.out
  } else {
    val errorBoundEncoder = Module(new PositiveUInt32ToBinary64)
    errorBoundEncoder.io.in := configReg.absErrorBound
    stagedWriter.io.cfg.bits.errorBoundBits := errorBoundEncoder.io.out
  }
  stagedWriter.io.cfg.bits.quantizerRadius :=
    Sz3IntConstants.QuantRadius.U
  stagedWriter.io.cfg.bits.unpredictableCount :=
    unpredictableCountReg
  stagedWriter.io.cfg.bits.treeByteCount := derivedTreeBytes
  stagedWriter.io.cfg.bits.entropyByteCount :=
    entropyInfoReg.byteCount
  stagedWriter.io.tree.valid := stagedPairValid
  stagedWriter.io.tree.bits := treeReg

  val stagedOutput = Wire(Decoupled(new ByteBeat(1)))
  if (useRegisteredStagedOutputHandoff) {
    // Register the completed writer beat before top-level byte accounting and
    // error/result logic. The buffer is inside childReset, so recovery cannot
    // leak a reserved byte from a failed frame.
    val outputHandoff = withReset(childReset) {
      Module(new ElasticBuffer(
        new ByteBeat(1),
        entries = if (useIsolatedStagedOutputReady) 2 else 1,
        isolateReady = useIsolatedStagedOutputReady
      ))
    }
    outputHandoff.io.in <> stagedWriter.io.out
    stagedOutput <> outputHandoff.io.out
  } else {
    stagedOutput <> stagedWriter.io.out
  }
  io.out.valid := activeReg && stagedOutput.valid
  io.out.bits := stagedOutput.bits
  stagedOutput.ready := activeReg && io.out.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  traversal.io.result.ready := activeReg
  val traversalFailure =
    traversal.io.result.valid &&
      traversal.io.result.bits.status =/= StreamStatus.Success

  val inputFire = io.in.fire
  val outputFire = io.out.fire
  val nextInputItems = inputItemsReg + inputFire.asUInt
  val nextOutputBytes =
    outputBytesReg + Mux(outputFire, io.out.bits.nBytes, 0.U)
  val outputCompletionEvent =
    if (useRegisteredStagedCompletionHandoff)
      outputCompletionValidReg
    else outputFire && io.out.bits.frameEnd
  val outputCompletionCount =
    if (useRegisteredStagedCompletionHandoff)
      outputCompletionCountReg
    else nextOutputBytes
  val outputCompletionTraversalDone =
    if (useRegisteredStagedCompletionHandoff)
      outputCompletionTraversalDoneReg
    else traversalDoneReg
  val outputCompletionInvalid =
    outputCompletionEvent &&
      (outputCompletionCount =/= stagedCountReg ||
        !outputCompletionTraversalDone)

  def publishSuccess(outputCount: UInt): Unit = {
    activeReg := false.B
    if (!useEarlySuccessResultPreparation) {
      resultReg.frameId := configReg.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputItemsReg
      resultReg.outputItems(0) := outputCount
      resultReg.outputBytes(0) := outputCount
      resultReg.blockCount := 0.U
    }
    resultValidReg := true.B
  }

  val childErrors = Seq(
    storageError,
    entropy.io.error,
    sideSerializer.io.error,
    stagedWriter.io.error
  )
  val childErrorRaw = childErrors.map(_.valid).reduce(_ || _)
  val childStatusRaw = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits)
  )
  val selectedChildError =
    if (useRegisteredChildErrorHandoff) {
      // Child blocks terminate themselves on an error. Capturing their pulse
      // here removes recovery-only validation logic from the synchronous reset
      // fanout without allowing another child transaction to complete.
      val errorReg = RegInit(false.B)
      val statusReg = RegInit(StreamStatus.InternalError)
      errorReg := false.B
      when(activeReg && childErrorRaw) {
        errorReg := true.B
        statusReg := childStatusRaw
      }
      (errorReg, statusReg)
    } else {
      (childErrorRaw, childStatusRaw)
    }
  val childError = selectedChildError._1
  val childStatus = selectedChildError._2
  val runtimeError =
    activeReg && (
      metadataError || stagedCapacityError ||
        traversalFailure || childError ||
        outputCompletionInvalid
    )
  val runtimeStatus = Mux(
    metadataError || outputCompletionInvalid,
    StreamStatus.ProtocolViolation,
    Mux(
      stagedCapacityError,
      StreamStatus.CapacityExceeded,
      Mux(
        traversalFailure,
        traversal.io.result.bits.status,
        childStatus
      )
    )
  )

  when(io.cfg.fire) {
    configReg := io.cfg.bits
    metadataAcceptedReg := false.B
    unpredictableCountReg := 0.U
    traversalDoneReg := false.B
    treeValidReg := false.B
    entropyInfoValidReg := false.B
    frameInfoPublishedReg := false.B
    stagedCountReg := 0.U
    inputItemsReg := 0.U
    outputBytesReg := 0.U

    when(cfgInvalid) {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.otherwise {
      activeReg := true.B
    }
  }

  when(inputFire) {
    inputItemsReg := nextInputItems
  }
  when(storageMetadata.fire && !metadataInvalid) {
    metadataAcceptedReg := true.B
    unpredictableCountReg :=
      storageMetadata.bits.unpredictableCount
  }
  when(traversal.io.result.fire &&
      traversal.io.result.bits.status === StreamStatus.Success) {
    traversalDoneReg := true.B
  }
  when(io.info.fire) {
    frameInfoPublishedReg := true.B
    stagedCountReg := derivedStagedCount
    if (useEarlySuccessResultPreparation) {
      // These fields are known before byte replay. Preparing them here keeps
      // the final serializer marker off every wide result-register enable.
      resultReg.frameId := configReg.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputItemsReg
      resultReg.outputItems(0) := derivedStagedCount
      resultReg.outputBytes(0) := derivedStagedCount
      resultReg.blockCount := 0.U
    }
  }
  when(stagedWriter.io.cfg.fire) {
    treeValidReg := false.B
    entropyInfoValidReg := false.B
  }
  when(outputFire) {
    outputBytesReg := nextOutputBytes
    when(io.out.bits.frameEnd) {
      if (useRegisteredStagedCompletionHandoff) {
        outputCompletionValidReg := true.B
        outputCompletionCountReg := nextOutputBytes
        outputCompletionTraversalDoneReg := traversalDoneReg
      } else {
        when(!outputCompletionInvalid) {
          publishSuccess(nextOutputBytes)
        }
      }
    }
  }

  if (useRegisteredStagedCompletionHandoff) {
    when(activeReg && outputCompletionValidReg &&
        !outputCompletionInvalid) {
      publishSuccess(outputCompletionCountReg)
    }
  }

  when(runtimeError) {
    pipelineResetReg := true.B
    activeReg := false.B
    metadataAcceptedReg := false.B
    treeValidReg := false.B
    entropyInfoValidReg := false.B
    frameInfoPublishedReg := false.B
    resultReg.frameId := configReg.frameId
    resultReg.status := runtimeStatus
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItemsReg
    resultReg.outputItems(0) := outputBytesReg
    resultReg.outputBytes(0) := outputBytesReg
    resultReg.blockCount := 0.U
    resultValidReg := true.B
  }
}

/**
  * Complete bounded pre-Zstd SZ3 staged-payload-to-sample composition.
  *
  * The staged reader validates the full byte record before replay. Its
  * descriptor is checked against the fixed anchor-free integer mode and its
  * binary64 error bound is converted exactly to UInt32. Unpredictable bytes are
  * parsed in groups of four and joined with decoded indices by the existing
  * traversal inverse. The top additionally checks that the number of index-zero
  * symbols agrees with the staged unpredictable count before any sample drains.
  */
class Sz3StagedToSampleDecompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxEntropyBytes: Int = 128,
    val maxStagedBytes: Int = 8192,
    val moduleId: Int = 473,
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
    val useBinary32Arithmetic: Boolean = false,
    val useRegisteredDescriptorHandoff: Boolean = false,
    val useRegisteredDecodedDescriptorHandoff: Boolean = false,
    val useRegisteredTraversalErrorHandoff: Boolean = false
) extends Module {
  protected def expediteBinary32Prediction: Boolean = false
  protected def binary32DisplacementSchedule:Sz3DisplacementSchedule=Sz3DisplacementSchedule.Serial
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  require(maxCodeBits >= 1 &&
    (useDirectTreeDecoder ||
      maxCodeBits >= math.max(1, maxCodeEntries - 1)))
  require(maxEntropyBytes >= 1)
  require(maxStagedBytes >= 102)
  require(moduleId >= 0 && moduleId < (1 << 16))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Sz3StagedPayloadReadConfig(maxStagedBytes)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val info = Decoupled(
      new Sz3DecodedStagedFrameInfo(maxSamples))
    val out = Decoupled(
      new SampleBeat(1, Sz3IntConstants.SampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  val stagedReader = withReset(childReset) {
    Module(new Sz3StagedEntropyReader(
      maxSamples,
      maxCodeEntries,
      maxCodeBits,
      maxEntropyBytes,
      maxStagedBytes,
      useRegisteredTreeByteHandoff = useRegisteredTreeByteHandoff,
      useSynchronousPayloadStorage =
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
      useRegisteredDescriptorHandoff =
        useRegisteredDescriptorHandoff
    ))
  }

  // The optional queue cuts descriptor validation and fanout away from the
  // staged-reader storage clock region without changing any descriptor field.
  private val MaxTreeBytes = 13 + 7 * (2 * maxCodeEntries - 1)
  val descriptorValid = Wire(Bool())
  val descriptorBits = Wire(new Sz3StagedPayloadDescriptor(
    maxSamples, MaxTreeBytes, maxEntropyBytes
  ))
  val descriptorReady = Wire(Bool())
  if (useRegisteredDescriptorHandoff) {
    val descriptorHandoff = withReset(childReset) {
      Module(new Queue(
        new Sz3StagedPayloadDescriptor(
          maxSamples, MaxTreeBytes, maxEntropyBytes
        ),
        entries = 1,
        pipe = false,
        flow = false
      ))
    }
    descriptorHandoff.io.enq <> stagedReader.io.descriptor
    descriptorValid := descriptorHandoff.io.deq.valid
    descriptorBits := descriptorHandoff.io.deq.bits
    descriptorHandoff.io.deq.ready := descriptorReady
  } else {
    descriptorValid := stagedReader.io.descriptor.valid
    descriptorBits := stagedReader.io.descriptor.bits
    stagedReader.io.descriptor.ready := descriptorReady
  }
  val descriptorFire = descriptorValid && descriptorReady

  val sideParser = withReset(childReset) {
    Module(new FixedInt32LittleEndianParser(maxSamples))
  }
  require(!useExplicitBlockRamUnpredictableQueue ||
    useSynchronousUnpredictableQueue,
    "explicit unpredictable storage requires the synchronous queue")

  val sideValueEnqueueReady = Wire(Bool())
  val sideValueDequeueValid = Wire(Bool())
  val sideValueDequeueBits = Wire(new Sz3UnpredictableValue)
  val sideValueDequeueReady = Wire(Bool())

  if (useSynchronousUnpredictableQueue) {
    // The staged format places every raw value before the entropy payload, so
    // this frame-depth FIFO must admit a complete all-unpredictable frame.
    // Its small response queue hides synchronous-memory latency without
    // changing the traversal's ordinary Decoupled input contract.
    val sideValues = withReset(childReset) {
      Module(new SynchronousScalarFifo(
        maxSamples,
        Sz3IntConstants.SampleBits,
        responseDepth = 3,
        useExplicitBlockRam = useExplicitBlockRamUnpredictableQueue
      ))
    }
    sideValues.io.enq.valid := sideParser.io.out.valid
    sideValues.io.enq.bits := sideParser.io.out.bits
    sideValueEnqueueReady := sideValues.io.enq.ready
    sideValueDequeueValid := sideValues.io.deq.valid
    sideValueDequeueBits.value := sideValues.io.deq.bits
    sideValues.io.deq.ready := sideValueDequeueReady
  } else {
    val sideValues = withReset(childReset) {
      Module(new Queue(new Sz3UnpredictableValue, maxSamples))
    }
    sideValues.io.enq.valid := sideParser.io.out.valid
    sideValues.io.enq.bits.value := sideParser.io.out.bits
    sideValueEnqueueReady := sideValues.io.enq.ready
    sideValueDequeueValid := sideValues.io.deq.valid
    sideValueDequeueBits := sideValues.io.deq.bits
    sideValues.io.deq.ready := sideValueDequeueReady
  }
  val traversal = withReset(childReset) {
    Module(new Sz3TraversalDecompressor(
      maxSamples,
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
      displacementSchedule=binary32DisplacementSchedule,
      useBinary32Arithmetic = useBinary32Arithmetic,
      expediteExactPredictionScale = expediteBinary32Prediction,
      useRegisteredChildErrorHandoff =
        useRegisteredTraversalErrorHandoff
    ))
  }
  val decodedErrorBoundRaw = Wire(UInt(32.W))
  val decodedErrorBoundValidRaw = Wire(Bool())
  if (useBinary32Arithmetic) {
    val errorBoundDecoder = Module(new PositiveBinary64ToBinary32Exact)
    errorBoundDecoder.io.in :=
      descriptorBits.errorBoundBits
    decodedErrorBoundRaw := errorBoundDecoder.io.out
    decodedErrorBoundValidRaw := errorBoundDecoder.io.valid
  } else {
    val errorBoundDecoder = Module(new PositiveBinary64ToUInt32)
    errorBoundDecoder.io.in :=
      descriptorBits.errorBoundBits
    decodedErrorBoundRaw := errorBoundDecoder.io.out
    decodedErrorBoundValidRaw := errorBoundDecoder.io.valid
  }

  val decodedErrorBound = Wire(UInt(32.W))
  val decodedErrorBoundValid = Wire(Bool())
  val descriptorQualifiedValid = Wire(Bool())
  val descriptorMayRetire = Wire(Bool())
  // At production depth the descriptor RAM output, binary64-to-binary32
  // conversion, validity checks, and traversal resets otherwise form one
  // routing-dominated path. This optional handoff captures the converted
  // bound and its exactness result together, while retaining the descriptor
  // until every consumer accepts that registered decision. The extra cycle
  // changes latency only; valid and malformed descriptors keep the same
  // externally visible success/error behavior.
  if (useRegisteredDecodedDescriptorHandoff) {
    val decodedErrorBoundReg = withReset(childReset) {
      RegInit(0.U(32.W))
    }
    val decodedErrorBoundValidReg = withReset(childReset) {
      RegInit(false.B)
    }
    val descriptorDecodeCapturedReg = withReset(childReset) {
      RegInit(false.B)
    }
    dontTouch(decodedErrorBoundReg)
    dontTouch(decodedErrorBoundValidReg)
    dontTouch(descriptorDecodeCapturedReg)
    when(descriptorValid && !descriptorDecodeCapturedReg) {
      decodedErrorBoundReg := decodedErrorBoundRaw
      decodedErrorBoundValidReg := decodedErrorBoundValidRaw
      descriptorDecodeCapturedReg := true.B
    }.elsewhen(descriptorFire) {
      descriptorDecodeCapturedReg := false.B
    }
    decodedErrorBound := decodedErrorBoundReg
    decodedErrorBoundValid := decodedErrorBoundValidReg
    descriptorQualifiedValid := descriptorValid && descriptorDecodeCapturedReg
    descriptorMayRetire := descriptorDecodeCapturedReg
  } else {
    decodedErrorBound := decodedErrorBoundRaw
    decodedErrorBoundValid := decodedErrorBoundValidRaw
    descriptorQualifiedValid := descriptorValid
    descriptorMayRetire := true.B
  }

  val activeReg = RegInit(false.B)
  val drainingReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg =
    Reg(new Sz3StagedPayloadReadConfig(maxStagedBytes))
  val descriptorAcceptedReg = RegInit(false.B)
  val expectedSideCountReg =
    RegInit(0.U(log2Ceil(maxSamples + 1).W))
  val zeroIndexCountReg =
    RegInit(0.U(log2Ceil(maxSamples + 1).W))
  val inputBytesReg = RegInit(0.U(64.W))
  val outputItemsReg = RegInit(0.U(64.W))
  val pendingErrorStatusReg =
    RegInit(StreamStatus.MalformedStream)
  val runtimeErrorPendingReg = RegInit(false.B)
  val runtimeErrorStatusReg = RegInit(StreamStatus.MalformedStream)
  runtimeErrorPendingReg := false.B
  val resultReg = Reg(new FrameResult(1))

  val cfgInvalid =
    io.cfg.bits.stagedByteCount < 102.U ||
      io.cfg.bits.stagedByteCount > maxStagedBytes.U
  val canStart = !activeReg && !resultValidReg
  stagedReader.io.cfg.valid :=
    io.cfg.valid && canStart && !cfgInvalid
  stagedReader.io.cfg.bits := io.cfg.bits
  io.cfg.ready :=
    canStart && Mux(cfgInvalid, true.B, stagedReader.io.cfg.ready)

  stagedReader.io.in.valid :=
    activeReg && !drainingReg && !runtimeErrorPendingReg &&
      io.in.valid
  stagedReader.io.in.bits := io.in.bits
  io.in.ready := Mux(
    activeReg && drainingReg,
    true.B,
    activeReg && !runtimeErrorPendingReg && stagedReader.io.in.ready
  )

  val descriptorInvalid =
    descriptorBits.blockSize =/= 32.U ||
      descriptorBits.interpolationId =/= 0.U ||
      descriptorBits.traversalDirection =/= 0.U ||
      descriptorBits.anchorStride =/= 4096.U ||
      descriptorBits.ebAlphaBits =/=
        "h3ff0000000000000".U ||
      descriptorBits.ebBetaBits =/=
        "h3ff0000000000000".U ||
      descriptorBits.quantizerRadius =/=
        Sz3IntConstants.QuantRadius.U ||
      !decodedErrorBoundValid
  val descriptorConsumersReady =
    traversal.io.cfg.ready && sideParser.io.cfg.ready && io.info.ready
  val validDescriptor =
    descriptorQualifiedValid && !descriptorInvalid

  traversal.io.cfg.valid :=
    validDescriptor && sideParser.io.cfg.ready && io.info.ready
  traversal.io.cfg.bits.frameId :=
    descriptorBits.frameId
  traversal.io.cfg.bits.sampleCount :=
    descriptorBits.sampleCount
  traversal.io.cfg.bits.absErrorBound := decodedErrorBound
  sideParser.io.cfg.valid :=
    validDescriptor && traversal.io.cfg.ready && io.info.ready
  sideParser.io.cfg.bits.frameId :=
    descriptorBits.frameId
  sideParser.io.cfg.bits.itemCount :=
    descriptorBits.unpredictableCount
  io.info.valid :=
    validDescriptor && traversal.io.cfg.ready && sideParser.io.cfg.ready
  io.info.bits.frameId :=
    descriptorBits.frameId
  io.info.bits.sampleCount :=
    descriptorBits.sampleCount
  io.info.bits.absErrorBound := decodedErrorBound
  descriptorReady :=
    descriptorMayRetire && Mux(descriptorInvalid, true.B, descriptorConsumersReady)
  val descriptorError =
    descriptorFire && descriptorInvalid

  sideParser.io.in <> stagedReader.io.unpredictable
  // Buffer the complete side stream: staged raw values precede tree/entropy.
  sideParser.io.out.ready := sideValueEnqueueReady
  traversal.io.unpredictable.valid := sideValueDequeueValid
  traversal.io.unpredictable.bits := sideValueDequeueBits
  sideValueDequeueReady := traversal.io.unpredictable.ready

  val currentIndexIsZero =
    stagedReader.io.index.bits.quantIndex === 0.U
  val nextZeroIndexCount =
    zeroIndexCountReg + currentIndexIsZero.asUInt
  val indexSemanticInvalid =
    descriptorAcceptedReg && stagedReader.io.index.valid && (
      (currentIndexIsZero &&
        zeroIndexCountReg >= expectedSideCountReg) ||
        (stagedReader.io.index.bits.frameEnd &&
          nextZeroIndexCount =/= expectedSideCountReg)
    )

  traversal.io.index.valid :=
    stagedReader.io.index.valid && !indexSemanticInvalid
  traversal.io.index.bits := stagedReader.io.index.bits
  stagedReader.io.index.ready :=
    Mux(indexSemanticInvalid, true.B, traversal.io.index.ready)

  io.out.valid := activeReg && !drainingReg &&
    !runtimeErrorPendingReg && traversal.io.out.valid
  io.out.bits := traversal.io.out.bits
  traversal.io.out.ready :=
    activeReg && !drainingReg && !runtimeErrorPendingReg && io.out.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  traversal.io.result.ready :=
    activeReg && !drainingReg && !resultValidReg

  val inputFire = io.in.fire
  val nextInputBytes = inputBytesReg + inputFire.asUInt
  val outputFire = io.out.fire
  val nextOutputItems = outputItemsReg + outputFire.asUInt
  val indexFire =
    stagedReader.io.index.fire && !indexSemanticInvalid

  val traversalFailure =
    traversal.io.result.valid &&
      traversal.io.result.bits.status =/= StreamStatus.Success
  val childErrors = Seq(
    stagedReader.io.error,
    sideParser.io.error
  )
  val childError = childErrors.map(_.valid).reduce(_ || _)
  val runtimeError =
    activeReg && !drainingReg &&
      (descriptorError || indexSemanticInvalid ||
        traversalFailure || childError)
  val runtimeStatus = Mux(
    descriptorError || indexSemanticInvalid,
    StreamStatus.ProtocolViolation,
    Mux(
      traversalFailure,
      traversal.io.result.bits.status,
      MuxCase(
        StreamStatus.InternalError,
        childErrors.map(error => error.valid -> error.bits)
      )
    )
  )
  // Register the error decision before asserting the high-fanout child reset.
  // Semantic-invalid index beats are already withheld in the detection cycle.
  when(runtimeError && !runtimeErrorPendingReg) {
    runtimeErrorPendingReg := true.B
    runtimeErrorStatusReg := runtimeStatus
  }

  when(io.cfg.fire) {
    configReg := io.cfg.bits
    descriptorAcceptedReg := false.B
    expectedSideCountReg := 0.U
    zeroIndexCountReg := 0.U
    inputBytesReg := 0.U
    outputItemsReg := 0.U
    drainingReg := false.B

    when(cfgInvalid) {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.otherwise {
      activeReg := true.B
    }
  }

  when(inputFire) {
    inputBytesReg := nextInputBytes
  }
  when(descriptorFire && !descriptorInvalid) {
    descriptorAcceptedReg := true.B
    expectedSideCountReg :=
      descriptorBits.unpredictableCount
    zeroIndexCountReg := 0.U
  }
  when(indexFire && currentIndexIsZero) {
    zeroIndexCountReg := nextZeroIndexCount
  }
  when(outputFire) {
    outputItemsReg := nextOutputItems
  }

  when(traversal.io.result.fire &&
      traversal.io.result.bits.status === StreamStatus.Success) {
    activeReg := false.B
    resultReg.frameId := configReg.frameId
    resultReg.status := StreamStatus.Success
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg
    resultReg.outputItems(0) := outputItemsReg
    resultReg.outputBytes(0) := outputItemsReg << 2
    resultReg.blockCount := 0.U
    resultValidReg := true.B
  }

  when(runtimeErrorPendingReg) {
    pipelineResetReg := true.B
    descriptorAcceptedReg := false.B
    pendingErrorStatusReg := runtimeErrorStatusReg
    when(inputBytesReg < configReg.stagedByteCount) {
      drainingReg := true.B
    }.otherwise {
      activeReg := false.B
      drainingReg := false.B
      resultReg.frameId := configReg.frameId
      resultReg.status := runtimeErrorStatusReg
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := outputItemsReg
      resultReg.outputBytes(0) := outputItemsReg << 2
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  when(activeReg && drainingReg && inputFire &&
      nextInputBytes >= configReg.stagedByteCount) {
    activeReg := false.B
    drainingReg := false.B
    resultReg.frameId := configReg.frameId
    resultReg.status := pendingErrorStatusReg
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := nextInputBytes
    resultReg.outputItems(0) := outputItemsReg
    resultReg.outputBytes(0) := outputItemsReg << 2
    resultReg.blockCount := 0.U
    resultValidReg := true.B
  }
}

object EmitSz3SampleToStagedCompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3SampleToStagedCompressor(64, 16, 16, 8192),
    Array("--target-dir", "build/sz3_sample_to_staged_compressor")
  )
}

/**
  * Emits the exact-byte staged compressor with the frequency-oriented entropy
  * recipe. Keeping this as a separate emitter preserves the baseline recipe
  * while allowing complete-pipeline timing and resource comparisons.
  */
object EmitSz3SampleToStagedCompressorFrequencyCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3SampleToStagedCompressor(
      64,
      16,
      16,
      8192,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSideHandoff = false,
      useRegisteredDenseSidePrevalidation = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true
    ),
    Array(
      "--target-dir",
      "build/sz3_sample_to_staged_compressor_frequency_candidate"
    )
  )
}

/**
  * Emits the accepted production-storage recipe with the wide retained frame
  * plus entropy-symbol and entropy-byte replay replaced by independently
  * addressed block memories.
  */
object EmitSz3SampleToStagedCompressorExplicitDenseSideStorage
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3SampleToStagedCompressor(
      64,
      16,
      16,
      8192,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSideHandoff = false,
      useRegisteredDenseSidePrevalidation = true,
      useSynchronousDenseSideStorage = true,
      useExplicitBlockRamDenseSideStorage = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useRegisteredChildErrorHandoff = true,
      useExplicitBlockRamEntropyByteStorage = true,
      useExplicitBlockRamEntropySymbolStorage = true,
      useSynchronousReconstructedBuffer = true,
      useExplicitBlockRamReconstructedBuffer = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_sample_to_staged_compressor_explicit_dense_side_storage"
    )
  )
}

/** Emits the accepted frequency recipe with synchronous feedback storage. */
object EmitSz3SampleToStagedCompressorSyncReconstructedBuffer
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3SampleToStagedCompressor(
      64,
      16,
      16,
      8192,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSideHandoff = false,
      useRegisteredDenseSidePrevalidation = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useSynchronousReconstructedBuffer = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_sample_to_staged_compressor_sync_reconstructed_buffer"
    )
  )
}

object EmitSz3StagedToSampleDecompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(64, 16, 16, 128, 8192),
    Array("--target-dir", "build/sz3_staged_to_sample_decompressor")
  )
}

/** Emits the complete inverse with both measured timing/storage candidates. */
object EmitSz3StagedToSampleDecompressorSyncBufferPipelinedReconstructor
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true
    ),
    Array("--target-dir",
      "build/" +
        "sz3_staged_to_sample_sync_buffer_pipelined_reconstructor")
  )
}

/** Emits the complete inverse with all measured traversal timing boundaries. */
object EmitSz3StagedToSampleDecompressorFrequencyCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true
    ),
    Array("--target-dir",
      "build/sz3_staged_to_sample_decompressor_frequency_candidate")
  )
}

/** Emits the staged inverse around the ping-pong traversal value stores. */
object EmitSz3StagedToSampleDecompressorDualBankSharedValueStoreCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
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
        "sz3_staged_to_sample_decompressor_dual_bank_shared_value_store_candidate"
    )
  )
}

/**
  * Emits the complete inverse with the traversal candidates plus a registered
  * staged-tree replay boundary targeting the measured splitter/parser path.
  */
object EmitSz3StagedToSampleDecompressorRegisteredTreeByteHandoffCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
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
        "sz3_staged_to_sample_registered_tree_byte_handoff_candidate"
    )
  )
}

/**
  * Emits the complete inverse with BRAM-eligible staged payload retention,
  * the registered tree-byte boundary, and the qualified traversal recipe.
  */
object EmitSz3StagedToSampleDecompressorSyncPayloadStorageCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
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
        "sz3_staged_to_sample_sync_payload_storage_candidate"
    )
  )
}

/**
  * Emits the complete RAM-backed inverse with incremental tree validation.
  * This is the third and final local SZ3 timing candidate.
  */
object EmitSz3StagedToSampleDecompressorIncrementalTreeValidationCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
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
        "sz3_staged_to_sample_incremental_tree_validation_candidate"
    )
  )
}
/**
  * Emits the complete RAM-backed inverse with streamed tree loading and direct
  * memory-backed prefix decoding instead of full codebook reconstruction.
  */
object EmitSz3StagedToSampleDecompressorDirectTreeDecoderCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useDirectTreeDecoder = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_staged_to_sample_direct_tree_decoder_candidate"
    )
  )
}

/**
  * Emits the complete inverse with narrow memory-backed tree parsing,
  * iterative topology validation, and direct memory-backed prefix decoding.
  */
object EmitSz3StagedToSampleDecompressorStreamingTreeParserCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useDirectTreeDecoder = true,
      useStreamingTreeParser = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_staged_to_sample_streaming_tree_parser_candidate"
    )
  )
}

/**
  * Emits the accepted complete inverse recipe with its final frame-depth raw
  * unpredictable-value queue mapped onto the explicit addressed-memory FIFO.
  */
object EmitSz3StagedToSampleDecompressorExplicitUnpredictableQueueCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useDirectTreeDecoder = true,
      useStreamingTreeParser = true,
      useRegisteredCollectionDecode = true,
      useSynchronousUnpredictableQueue = true,
      useExplicitBlockRamUnpredictableQueue = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_staged_to_sample_explicit_unpredictable_queue_candidate"
    )
  )
}

/**
  * Emits the accepted 64-sample inverse with one-byte-per-cycle staged
  * collection. All parser, reconstruction, and storage choices otherwise
  * match the current scorecard recipe.
  */
object EmitSz3StagedToSampleDecompressorPipelinedCollectionCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useDirectTreeDecoder = true,
      useStreamingTreeParser = true,
      useRegisteredCollectionDecode = true,
      usePipelinedCollectionDecode = true,
      useSynchronousUnpredictableQueue = true,
      useExplicitBlockRamUnpredictableQueue = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_staged_to_sample_pipelined_collection_candidate"
    )
  )
}

/**
  * Emits the complete narrow-tree inverse with the staged splitter's
  * registered collection/validation timing boundary enabled.
  */
object EmitSz3StagedToSampleDecompressorRegisteredCollectionCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      64, 16, 16, 128, 8192,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useDirectTreeDecoder = true,
      useStreamingTreeParser = true,
      useRegisteredCollectionDecode = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_staged_to_sample_registered_collection_candidate"
    )
  )
}
/**
  * Emits the selected forward recipe at the 4,096-sample planning depth.
  *
  * Reconstructed values, traversal indices/side values, entropy symbols, and
  * completed entropy bytes all use explicit addressed block memories. The
  * 16-symbol/16-bit entropy contract is unchanged from the bounded reference.
  */
object EmitSz3SampleToStagedCompressorAllFrameStorage4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3SampleToStagedCompressor(
      4096,
      16,
      16,
      32768,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSideHandoff = false,
      useRegisteredDenseSidePrevalidation = true,
      useSynchronousDenseSideStorage = true,
      useExplicitBlockRamDenseSideStorage = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useRegisteredChildErrorHandoff = true,
      useSynchronousReconstructedBuffer = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useExplicitBlockRamEntropyByteStorage = true,
      useExplicitBlockRamEntropySymbolStorage = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_sample_to_staged_compressor_all_frame_storage_4096"
    )
  )
}

/**
  * Emits the production-depth true-dual-port feedback candidate.
  *
  * One true-dual-port reconstructed-value BRAM reads the source sample and
  * first prediction neighbour together; a second-neighbour read follows only
  * for linear and extrapolation visits. All other selected storage, entropy,
  * recovery, and format boundaries remain identical to the compact recipe.
  */
object EmitSz3SampleToStagedCompressorAllFrameStorage4096DualPortFeedbackReadsCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3SampleToStagedCompressor(
      4096,
      16,
      16,
      32768,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSideHandoff = false,
      useRegisteredDenseSidePrevalidation = true,
      useSynchronousDenseSideStorage = true,
      useExplicitBlockRamDenseSideStorage = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useRegisteredChildErrorHandoff = true,
      useSynchronousReconstructedBuffer = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useExplicitBlockRamEntropyByteStorage = true,
      useExplicitBlockRamEntropySymbolStorage = true,
      useDualPortReconstructedBufferReads = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_sample_to_staged_all_frame_storage_4096_dual_port_feedback_reads_candidate"
    )
  )
}

/**
  * Emits the production-depth forward feedback-bandwidth candidate.
  *
  * Three exact reconstructed-value BRAM replicas read the source sample and
  * two prediction neighbours together. All other selected storage, entropy,
  * recovery, and format boundaries remain identical to the compact recipe.
  */
object EmitSz3SampleToStagedCompressorAllFrameStorage4096ParallelFeedbackReadsCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3SampleToStagedCompressor(
      4096,
      16,
      16,
      32768,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSideHandoff = false,
      useRegisteredDenseSidePrevalidation = true,
      useSynchronousDenseSideStorage = true,
      useExplicitBlockRamDenseSideStorage = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useRegisteredChildErrorHandoff = true,
      useSynchronousReconstructedBuffer = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useExplicitBlockRamEntropyByteStorage = true,
      useExplicitBlockRamEntropySymbolStorage = true,
      useParallelReconstructedBufferReads = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_sample_to_staged_all_frame_storage_4096_parallel_feedback_reads_candidate"
    )
  )
}

/**
  * Emits the selected complete inverse at the 4,096-sample planning depth.
  *
  * The 32 KiB staged envelope covers the exact 24,887-byte worst case for
  * this 16-symbol/16-bit contract. Staged bytes, reconstructed values, and a
  * full frame of raw unpredictable values are all retained in explicit
  * addressed block memories; the bounded codec's byte format is unchanged.
  */
object EmitSz3StagedToSampleDecompressorAllFrameStorage4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      4096,
      16,
      16,
      8192,
      32768,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useDirectTreeDecoder = true,
      useStreamingTreeParser = true,
      useRegisteredCollectionDecode = true,
      useSynchronousUnpredictableQueue = true,
      useExplicitBlockRamUnpredictableQueue = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_staged_to_sample_all_frame_storage_4096"
    )
  )
}

/**
  * Emits the production-depth inverse with overlapped staged-byte collection.
  * This remains a separate promotion candidate until repeated post-route
  * timing confirms the 4,096-sample storage configuration at 300 MHz.
  */
object EmitSz3StagedToSampleDecompressorAllFrameStorage4096PipelinedCollectionCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      4096,
      16,
      16,
      8192,
      32768,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useDirectTreeDecoder = true,
      useStreamingTreeParser = true,
      useRegisteredCollectionDecode = true,
      usePipelinedCollectionDecode = true,
      useSynchronousUnpredictableQueue = true,
      useExplicitBlockRamUnpredictableQueue = true
    ),
    Array(
      "--target-dir",
      "build/" +
        "sz3_staged_to_sample_all_frame_storage_4096_pipelined_collection_candidate"
    )
  )
}

/**
  * Emits the selected forward recipe with the entropy capacity required by
  * the representative UInt16 frame at error bound one. The source samples are
  * widened losslessly to Int32. A complete-frame scan measured at most 49
  * distinct symbols and a 13-bit Huffman depth; the checked 16-bit contract
  * rejects deeper trees instead of truncating them, while a 32 KiB envelope
  * covers the resulting exact worst-case staged-record bound.
  */
object EmitSz3SampleToStagedCompressorDataset49Entry4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3SampleToStagedCompressor(
      4096,
      49,
      16,
      32768,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSideHandoff = false,
      useRegisteredDenseSidePrevalidation = true,
      useSynchronousDenseSideStorage = true,
      useExplicitBlockRamDenseSideStorage = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useRegisteredChildErrorHandoff = true,
      useSynchronousReconstructedBuffer = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useExplicitBlockRamEntropyByteStorage = true,
      useExplicitBlockRamEntropySymbolStorage = true
    ),
    Array(
      "--target-dir",
      "build/sz3_sample_to_staged_dataset_49_entry_4096"
    )
  )
}

/**
  * Emits the matching inverse for the representative-frame entropy contract.
  * It preserves the selected overlapped collection and addressed-memory
  * recipe while enlarging only the format capacities paired with the forward
  * emitter above.
  */
object EmitSz3StagedToSampleDecompressorDataset49Entry4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedToSampleDecompressor(
      4096,
      49,
      16,
      8192,
      32768,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useDirectTreeDecoder = true,
      useStreamingTreeParser = true,
      useRegisteredCollectionDecode = true,
      usePipelinedCollectionDecode = true,
      useSynchronousUnpredictableQueue = true,
      useExplicitBlockRamUnpredictableQueue = true
    ),
    Array(
      "--target-dir",
      "build/sz3_staged_to_sample_dataset_49_entry_4096"
    )
  )
}
