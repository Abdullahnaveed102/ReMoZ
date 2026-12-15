/*
 * ReMoZ | sz3 | Sz3AmdCompressedZstdCodec
 *
 * Selected SZ3 integer profile with the pinned compressed AMD Zstd backend.
 * - Definitions: Sz3AmdCompressedZstdCompressor, Sz3AmdCompressedZstdDecompressor,
 *   Sz3Binary32AmdCompressedZstdCompressor.
 */

package modularhwcomp.pipelines.sz3
import modularhwcomp.families.sz3.Sz3DisplacementSchedule

import chisel3._
import chisel3.util._
import modularhwcomp.formats.zstd.{
  AmdZstdCompressedFrameDecoder,
  AmdZstdCompressedFrameEncoder
}
import modularhwcomp.infrastructure.SynchronousByteStore
import modularhwcomp.protocol._

/**
  * Selected SZ3 integer profile with the pinned compressed AMD Zstd backend.
  *
  * SZ3 interpolation, linear quantization, unpredictable-value handling,
  * sparse Huffman coding, staged records, saved configuration, and the outer
  * file envelope remain unchanged. The canonical backend performs real LZ77,
  * Huffman/FSE coding, block selection, and RFC 8878 frame packing in hardware.
  * Because the compressed length is discovered at the terminal record, bytes
  * are first counted in an addressed store, then replayed after the existing
  * SZ3 file controller accepts the exact descriptor.
  */
class Sz3AmdCompressedZstdCompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxStagedBytes: Int = 8192,
    val moduleId: Int = 486,
    val useExplicitMemories: Boolean = true,
    val useBinary32Arithmetic: Boolean = false
) extends Module {
  protected def expediteBinary32Prediction: Boolean = false
  protected def requirePortableNativeDecode: Boolean = false
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(maxStagedBytes >= 128 && maxStagedBytes <= 131072)

  private val maxZstdBytes = maxStagedBytes + 64
  private val frameCountBits = log2Ceil(maxZstdBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3SampleToStagedConfig(maxSamples)))
    val in = Flipped(Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits)))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
  })

  private val implementation = Module(new Sz3SampleToExternalFileCompressor(
    maxSamples = maxSamples,
    maxCodeEntries = maxCodeEntries,
    maxCodeBits = maxCodeBits,
    maxStagedBytes = maxStagedBytes,
    maxCompressedBytes = maxZstdBytes,
    moduleId = moduleId,
    useIterativeHuffmanBuilder = true,
    usePipelinedSparseHistogram = true,
    useParentTableCodebookConverter = true,
    useEagerCaptureDenseSideReader = true,
    useIterativeQuantizer = true,
    useRegisteredVisitHandoff = true,
    useTrustedCodebookHandoff = true,
    useRegisteredDenseSidePrevalidation = true,
    useRegisteredDenseIndexHandoff = true,
    useTrustedTreeSerialization = true,
    useEarlySuccessResultPreparation = true,
    useRegisteredEntropyReplayHandoff = true,
    useRegisteredStorageMetadataHandoff = true,
    useRegisteredEntropyTreeHandoff = true,
    useRegisteredStagedOutputHandoff = true,
    useRegisteredStagedCompletionHandoff = true,
    useIsolatedStagedOutputReady = true,
    useIsolatedFileOutputReady = true,
    useRegisteredFileErrorHandoff = true,
    useRegisteredFileCompletionHandoff = true,
    useBoundedFileCounters = true,
    useSynchronousDenseSideStorage = true,
    useExplicitBlockRamDenseSideStorage = useExplicitMemories,
    useRegisteredChildErrorHandoff = true,
    useSynchronousReconstructedBuffer = true,
    useExplicitBlockRamReconstructedBuffer = useExplicitMemories,
    useExplicitBlockRamEntropyByteStorage = useExplicitMemories,
    useExplicitBlockRamEntropySymbolStorage = useExplicitMemories,
    useBinary32Arithmetic = useBinary32Arithmetic
  ) {
    override def desiredName: String = "Sz3SampleToExternalFileCompressor"
    override protected def expediteBinary32Prediction: Boolean =
      Sz3AmdCompressedZstdCompressor.this.expediteBinary32Prediction
    override protected def requirePortableNativeDecode: Boolean =
      Sz3AmdCompressedZstdCompressor.this.requirePortableNativeDecode
  })

  private val backendResetReg = RegInit(false.B)
  backendResetReg := false.B
  private val backendReset =
    reset.asBool || backendResetReg || implementation.io.zstdAbort.valid
  private val zstd = withReset(backendReset) {
    Module(new AmdZstdCompressedFrameEncoder)
  }
  private val compressedStore = withReset(backendReset) {
    Module(new SynchronousByteStore(
      maxBytes = maxZstdBytes,
      tagBits = 1,
      responseDepth = 3
    ))
  }

  private val activeReg = RegInit(false.B)
  private val frameCompleteReg = RegInit(false.B)
  private val completionSentReg = RegInit(false.B)
  private val failureReg = RegInit(false.B)
  private val failureStatusReg = RegInit(StreamStatus.InternalError)
  private val descriptorReg = Reg(new Sz3ExternalZstdDescriptor(
    maxStagedBytes, maxZstdBytes))
  private val collectCountReg = RegInit(0.U(frameCountBits.W))
  private val readIssueCountReg = RegInit(0.U(frameCountBits.W))
  private val replayCountReg = RegInit(0.U(frameCountBits.W))

  implementation.io.cfg <> io.cfg
  implementation.io.in <> io.in
  io.out <> implementation.io.out
  io.result <> implementation.io.result

  implementation.io.zstdRequest.ready := !activeReg

  zstd.io.in.valid :=
    activeReg && !failureReg && implementation.io.zstdInput.valid
  zstd.io.in.bits := implementation.io.zstdInput.bits
  implementation.io.zstdInput.ready :=
    activeReg && !failureReg && zstd.io.in.ready

  private val storeHasCapacity = collectCountReg < maxZstdBytes.U
  compressedStore.io.write.valid :=
    activeReg && !failureReg && storeHasCapacity && zstd.io.out.valid
  compressedStore.io.write.bits.address := collectCountReg
  compressedStore.io.write.bits.data := zstd.io.out.bits.data
  zstd.io.out.ready :=
    activeReg && !failureReg && storeHasCapacity &&
      compressedStore.io.write.ready

  implementation.io.zstdResponse.valid :=
    activeReg && !completionSentReg && (failureReg || frameCompleteReg)
  implementation.io.zstdResponse.bits.descriptor := descriptorReg
  implementation.io.zstdResponse.bits.status :=
    Mux(failureReg, failureStatusReg, StreamStatus.Success)

  private val replayEnabled =
    activeReg && completionSentReg && !failureReg
  compressedStore.io.read.valid :=
    replayEnabled && readIssueCountReg < descriptorReg.compressedByteCount
  compressedStore.io.read.bits.address := readIssueCountReg
  compressedStore.io.read.bits.tag := 0.U

  implementation.io.zstdOutput.valid :=
    replayEnabled && compressedStore.io.out.valid
  implementation.io.zstdOutput.bits.data := compressedStore.io.out.bits.data
  implementation.io.zstdOutput.bits.nBytes := 1.U
  implementation.io.zstdOutput.bits.frameStart := replayCountReg === 0.U
  implementation.io.zstdOutput.bits.frameEnd :=
    replayCountReg + 1.U === descriptorReg.compressedByteCount
  compressedStore.io.out.ready :=
    replayEnabled && implementation.io.zstdOutput.ready

  when(implementation.io.zstdRequest.fire) {
    activeReg := true.B
    frameCompleteReg := false.B
    completionSentReg := false.B
    failureReg := false.B
    descriptorReg.frameId := implementation.io.zstdRequest.bits.frameId
    descriptorReg.stagedByteCount :=
      implementation.io.zstdRequest.bits.stagedByteCount
    descriptorReg.compressedByteCount := 0.U
    collectCountReg := 0.U
    readIssueCountReg := 0.U
    replayCountReg := 0.U
  }
  when(compressedStore.io.write.fire) {
    val next = collectCountReg + 1.U
    collectCountReg := next
    when(zstd.io.out.bits.frameEnd) {
      descriptorReg.compressedByteCount := next
      frameCompleteReg := true.B
    }
  }
  when(activeReg && !failureReg && zstd.io.out.valid &&
      !storeHasCapacity) {
    failureReg := true.B
    failureStatusReg := StreamStatus.CapacityExceeded
  }
  when(zstd.io.error.valid) {
    failureReg := true.B
    failureStatusReg := zstd.io.error.bits
  }
  when(implementation.io.zstdResponse.fire) {
    when(failureReg) {
      activeReg := false.B
      backendResetReg := true.B
    }.otherwise {
      completionSentReg := true.B
    }
  }
  when(compressedStore.io.read.fire) {
    readIssueCountReg := readIssueCountReg + 1.U
  }
  when(implementation.io.zstdOutput.fire) {
    val next = replayCountReg + 1.U
    replayCountReg := next
    when(next === descriptorReg.compressedByteCount) {
      activeReg := false.B
      backendResetReg := true.B
    }
  }
  when(implementation.io.zstdAbort.valid) {
    activeReg := false.B
    backendResetReg := true.B
  }
}

/**
  * Reciprocal selected SZ3 profile using the pinned AMD Zstd decoder.
  *
  * The outer reader supplies exactly the compressed section declared by the
  * SZ3 envelope. Decoded staged bytes are counted into addressed storage and
  * released only after the expected staged length and the terminal marker both
  * agree. The backend is restricted to frames emitted by the paired encoder;
  * arbitrary corrupted-Zstd recovery is not claimed because the AMD core has
  * no malformed-bitstream status port.
  */
class Sz3AmdCompressedZstdDecompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxStagedBytes: Int = 8192,
    val moduleId: Int = 487,
    val useExplicitMemories: Boolean = true,
    val useBinary32Arithmetic: Boolean = false
) extends Module {
  protected def expediteBinary32Prediction: Boolean = false
  protected def binary32DisplacementSchedule: Sz3DisplacementSchedule = Sz3DisplacementSchedule.Serial
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(maxStagedBytes >= 128 && maxStagedBytes <= 131072)

  private val maxZstdBytes = maxStagedBytes + 64
  private val sampleCountBits = log2Ceil(maxSamples + 1)
  private val maxConfigBytes = 32 + (sampleCountBits + 7) / 8
  private val maxFileBytes = 16 + 8 + maxZstdBytes + maxConfigBytes
  private val stagedCountBits = log2Ceil(maxStagedBytes + 1)
  private val maxEntropyBytes = (maxSamples * maxCodeBits + 7) / 8

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3FileReadConfig(maxFileBytes)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  private val implementation = Module(new Sz3ExternalFileToSampleDecompressor(
    maxSamples = maxSamples,
    maxCodeEntries = maxCodeEntries,
    maxCodeBits = maxCodeBits,
    maxEntropyBytes = maxEntropyBytes,
    maxStagedBytes = maxStagedBytes,
    maxCompressedBytes = maxZstdBytes,
    moduleId = moduleId,
    useSynchronousReconstructedBuffer = true,
    usePipelinedReconstructor = true,
    useRegisteredVisitHandoff = true,
    useExplicitBlockRamReconstructedBuffer = useExplicitMemories,
    useSharedInverseValueStore = true,
    usePrefetchedSharedInverseValueStore = true,
    useDualBankSharedInverseValueStore = true,
    useRegisteredTreeByteHandoff = true,
    useSynchronousStagedPayloadStorage = true,
    useIncrementalTreeValidation = true,
    useDirectTreeDecoder = true,
    useStreamingTreeParser = true,
    useRegisteredCollectionDecode = true,
    usePipelinedCollectionDecode = true,
    useSynchronousUnpredictableQueue = true,
    useExplicitBlockRamUnpredictableQueue = useExplicitMemories,
    useRegisteredFileErrorHandoff = true,
    useRegisteredResultPreparation = true,
    useRegisteredDescriptorHandoff = true,
    useRegisteredDecodedDescriptorHandoff = true,
    useRegisteredTraversalErrorHandoff = true,
    useRegisteredStagedInfoValidation = true,
    useRegisteredConfigValidation = true,
    useBinary32Arithmetic = useBinary32Arithmetic
  ) {
    override def desiredName: String = "Sz3ExternalFileToSampleDecompressor"
    override protected def expediteBinary32Prediction: Boolean =
      Sz3AmdCompressedZstdDecompressor.this.expediteBinary32Prediction
    override protected def binary32DisplacementSchedule: Sz3DisplacementSchedule =
      Sz3AmdCompressedZstdDecompressor.this.binary32DisplacementSchedule
  })

  private val backendResetReg = RegInit(false.B)
  backendResetReg := false.B
  private val backendReset =
    reset.asBool || backendResetReg || implementation.io.zstdAbort.valid
  private val zstd = withReset(backendReset) {
    Module(new AmdZstdCompressedFrameDecoder)
  }
  private val stagedStore = withReset(backendReset) {
    Module(new SynchronousByteStore(
      maxBytes = maxStagedBytes,
      tagBits = 1,
      responseDepth = 3
    ))
  }

  private val activeReg = RegInit(false.B)
  private val compressedDoneReg = RegInit(false.B)
  private val collectionDoneReg = RegInit(false.B)
  private val completionSentReg = RegInit(false.B)
  private val failureReg = RegInit(false.B)
  private val failureStatusReg = RegInit(StreamStatus.MalformedStream)
  private val requestReg = Reg(new Sz3ExternalZstdDescriptor(
    maxStagedBytes, maxZstdBytes))
  private val collectCountReg = RegInit(0.U(stagedCountBits.W))
  private val readIssueCountReg = RegInit(0.U(stagedCountBits.W))
  private val replayCountReg = RegInit(0.U(stagedCountBits.W))

  implementation.io.cfg <> io.cfg
  implementation.io.in <> io.in
  io.out <> implementation.io.out
  io.result <> implementation.io.result

  implementation.io.zstdRequest.ready := !activeReg

  zstd.io.in.valid := activeReg && implementation.io.zstdInput.valid
  zstd.io.in.bits := implementation.io.zstdInput.bits
  implementation.io.zstdInput.ready := activeReg && zstd.io.in.ready

  private val expectedMore =
    collectCountReg < requestReg.stagedByteCount
  stagedStore.io.write.valid :=
    activeReg && !failureReg && expectedMore && zstd.io.out.valid
  stagedStore.io.write.bits.address := collectCountReg
  stagedStore.io.write.bits.data := zstd.io.out.bits.data
  zstd.io.out.ready :=
    activeReg && !failureReg && expectedMore &&
      stagedStore.io.write.ready

  private val successReady = compressedDoneReg && collectionDoneReg
  implementation.io.zstdResponse.valid :=
    activeReg && !completionSentReg &&
      Mux(failureReg, true.B, successReady)
  implementation.io.zstdResponse.bits.descriptor := requestReg
  implementation.io.zstdResponse.bits.status :=
    Mux(failureReg, failureStatusReg, StreamStatus.Success)

  private val replayEnabled =
    activeReg && completionSentReg && !failureReg
  stagedStore.io.read.valid :=
    replayEnabled && readIssueCountReg < requestReg.stagedByteCount
  stagedStore.io.read.bits.address := readIssueCountReg
  stagedStore.io.read.bits.tag := 0.U

  implementation.io.zstdOutput.valid :=
    replayEnabled && stagedStore.io.out.valid
  implementation.io.zstdOutput.bits.data := stagedStore.io.out.bits.data
  implementation.io.zstdOutput.bits.nBytes := 1.U
  implementation.io.zstdOutput.bits.frameStart := replayCountReg === 0.U
  implementation.io.zstdOutput.bits.frameEnd :=
    replayCountReg + 1.U === requestReg.stagedByteCount
  stagedStore.io.out.ready :=
    replayEnabled && implementation.io.zstdOutput.ready

  when(implementation.io.zstdRequest.fire) {
    activeReg := true.B
    compressedDoneReg := false.B
    collectionDoneReg := false.B
    completionSentReg := false.B
    failureReg := false.B
    requestReg := implementation.io.zstdRequest.bits
    collectCountReg := 0.U
    readIssueCountReg := 0.U
    replayCountReg := 0.U
  }
  when(implementation.io.zstdInput.fire &&
      implementation.io.zstdInput.bits.frameEnd) {
    compressedDoneReg := true.B
  }
  when(stagedStore.io.write.fire) {
    val next = collectCountReg + 1.U
    collectCountReg := next
    when(zstd.io.out.bits.frameEnd) {
      when(next === requestReg.stagedByteCount) {
        collectionDoneReg := true.B
      }.otherwise {
        failureReg := true.B
        failureStatusReg := StreamStatus.LengthMismatch
      }
    }
  }
  when(activeReg && !failureReg && zstd.io.out.valid && !expectedMore) {
    failureReg := true.B
    failureStatusReg := StreamStatus.LengthMismatch
  }
  when(zstd.io.error.valid) {
    failureReg := true.B
    failureStatusReg := zstd.io.error.bits
  }
  when(implementation.io.zstdResponse.fire) {
    when(failureReg) {
      activeReg := false.B
      backendResetReg := true.B
    }.otherwise {
      completionSentReg := true.B
    }
  }
  when(stagedStore.io.read.fire) {
    readIssueCountReg := readIssueCountReg + 1.U
  }
  when(implementation.io.zstdOutput.fire) {
    val next = replayCountReg + 1.U
    replayCountReg := next
    when(next === requestReg.stagedByteCount) {
      activeReg := false.B
      backendResetReg := true.B
    }
  }
  when(implementation.io.zstdAbort.valid) {
    activeReg := false.B
    backendResetReg := true.B
  }
}

/**
  * Complete numeric IEEE-binary32 SZ3 profile using the shared AMD Zstd core.
  *
  * Only the typed command boundary and binary32 arithmetic policy differ from
  * the signed-integer profile. Staged bytes, RFC 8878 backend, file envelope,
  * error recovery, and storage architecture remain shared.
  */
class Sz3Binary32AmdCompressedZstdCompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxStagedBytes: Int = 8192,
    val moduleId: Int = 488,
    val useExplicitMemories: Boolean = true,
    val expediteExactPredictionScale: Boolean = false,
    val portableNativeDecode: Boolean = false
) extends Module {
  def this(maxSamples: Int, maxCodeEntries: Int, maxCodeBits: Int, maxStagedBytes: Int,
      moduleId: Int, useExplicitMemories: Boolean) =
    this(maxSamples,maxCodeEntries,maxCodeBits,maxStagedBytes,moduleId,useExplicitMemories,false,false)
  def this(n:Int, entries:Int, bits:Int, staged:Int, id:Int, ram:Boolean, fast:Boolean) =
    this(n,entries,bits,staged,id,ram,fast,false)
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Sz3Binary32SampleToStagedConfig(maxSamples)))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
  })

  private val implementation = Module(new Sz3AmdCompressedZstdCompressor(
    maxSamples = maxSamples,
    maxCodeEntries = maxCodeEntries,
    maxCodeBits = maxCodeBits,
    maxStagedBytes = maxStagedBytes,
    moduleId = moduleId,
    useExplicitMemories = useExplicitMemories,
    useBinary32Arithmetic = true
  ) {
    override def desiredName: String = "Sz3AmdCompressedZstdCompressor"
    override protected def expediteBinary32Prediction: Boolean =
      Sz3Binary32AmdCompressedZstdCompressor.this.expediteExactPredictionScale
    override protected def requirePortableNativeDecode: Boolean =
      Sz3Binary32AmdCompressedZstdCompressor.this.portableNativeDecode
  })

  implementation.io.cfg.valid := io.cfg.valid
  io.cfg.ready := implementation.io.cfg.ready
  implementation.io.cfg.bits.frameId := io.cfg.bits.frameId
  implementation.io.cfg.bits.sampleCount := io.cfg.bits.sampleCount
  implementation.io.cfg.bits.absErrorBound := io.cfg.bits.errorBoundBits
  implementation.io.in <> io.in
  io.out <> implementation.io.out
  io.result <> implementation.io.result
}

/** Reciprocal complete numeric IEEE-binary32 SZ3 + AMD Zstd profile. */
class Sz3Binary32AmdCompressedZstdDecompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxStagedBytes: Int = 8192,
    val moduleId: Int = 489,
    val useExplicitMemories: Boolean = true,
    val expediteExactPredictionScale: Boolean = false,
    val displacementSchedule: Sz3DisplacementSchedule = Sz3DisplacementSchedule.Serial
) extends Module {
  def this(n:Int,e:Int,b:Int,m:Int,id:Int,ram:Boolean,fast:Boolean) =
    this(n,e,b,m,id,ram,fast,Sz3DisplacementSchedule.Serial)
  def this(maxSamples: Int, maxCodeEntries: Int, maxCodeBits: Int, maxStagedBytes: Int,
      moduleId: Int, useExplicitMemories: Boolean) =
    this(maxSamples,maxCodeEntries,maxCodeBits,maxStagedBytes,moduleId,useExplicitMemories,false)
  private val maxZstdBytes = maxStagedBytes + 64
  private val maxConfigBytes =
    32 + (log2Ceil(maxSamples + 1) + 7) / 8
  private val maxFileBytes =
    16 + 8 + maxZstdBytes + maxConfigBytes

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3FileReadConfig(maxFileBytes)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val result = Decoupled(new FrameResult(1))
  })

  private val implementation = Module(new Sz3AmdCompressedZstdDecompressor(
    maxSamples = maxSamples,
    maxCodeEntries = maxCodeEntries,
    maxCodeBits = maxCodeBits,
    maxStagedBytes = maxStagedBytes,
    moduleId = moduleId,
    useExplicitMemories = useExplicitMemories,
    useBinary32Arithmetic = true
  ) {
    override def desiredName: String = "Sz3AmdCompressedZstdDecompressor"
    override protected def expediteBinary32Prediction: Boolean =
      Sz3Binary32AmdCompressedZstdDecompressor.this.expediteExactPredictionScale
    override protected def binary32DisplacementSchedule: Sz3DisplacementSchedule =
      Sz3Binary32AmdCompressedZstdDecompressor.this.displacementSchedule
  })

  implementation.io.cfg <> io.cfg
  implementation.io.in <> io.in
  io.out <> implementation.io.out
  io.result <> implementation.io.result
}

object EmitSz3AmdCompressedZstdCompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3AmdCompressedZstdCompressor(64),
    Array("--target-dir", "build/sz3_amd_compressed_zstd_compressor_64")
  )
}

object EmitSz3AmdCompressedZstdDecompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3AmdCompressedZstdDecompressor(64),
    Array("--target-dir", "build/sz3_amd_compressed_zstd_decompressor_64")
  )
}

/** Emit the bounded SZ3 profile with up to 4,096 samples and 49 symbols. */
object EmitSz3AmdCompressedZstdCompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3AmdCompressedZstdCompressor(
      maxSamples = 4096,
      maxCodeEntries = 49,
      maxCodeBits = 16,
      maxStagedBytes = 32768
    ),
    Array("--target-dir", "build/sz3_amd_compressed_zstd_compressor_4096")
  )
}

/** Emit the reciprocal bounded 4,096-sample, 49-symbol SZ3 profile. */
object EmitSz3AmdCompressedZstdDecompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3AmdCompressedZstdDecompressor(
      maxSamples = 4096,
      maxCodeEntries = 49,
      maxCodeBits = 16,
      maxStagedBytes = 32768
    ),
    Array("--target-dir", "build/sz3_amd_compressed_zstd_decompressor_4096")
  )
}

object EmitSz3Binary32AmdCompressedZstdCompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32AmdCompressedZstdCompressor(64),
    Array("--target-dir",
      "build/sz3_binary32_amd_compressed_zstd_compressor_64")
  )
}

object EmitSz3Binary32AmdCompressedZstdDecompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32AmdCompressedZstdDecompressor(64),
    Array("--target-dir",
      "build/sz3_binary32_amd_compressed_zstd_decompressor_64")
  )
}

/** Emit the production-depth numeric FP32 SZ3 + AMD Zstd compressor. */
object EmitSz3Binary32AmdCompressedZstdCompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32AmdCompressedZstdCompressor(
      maxSamples = 4096,
      maxCodeEntries = 49,
      maxCodeBits = 16,
      maxStagedBytes = 32768
    ),
    Array("--target-dir",
      "build/sz3_binary32_amd_compressed_zstd_compressor_4096")
  )
}

/** Emit the reciprocal production-depth numeric FP32 complete profile. */
object EmitSz3Binary32AmdCompressedZstdDecompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32AmdCompressedZstdDecompressor(
      maxSamples = 4096,
      maxCodeEntries = 49,
      maxCodeBits = 16,
      maxStagedBytes = 32768
    ),
    Array("--target-dir",
      "build/sz3_binary32_amd_compressed_zstd_decompressor_4096")
  )
}
