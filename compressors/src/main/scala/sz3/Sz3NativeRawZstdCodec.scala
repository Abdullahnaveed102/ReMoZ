/*
 * ReMoZ | sz3 | Sz3NativeRawZstdCodec
 *
 * Complete selected SZ3 integer profile with an in-RTL Zstandard boundary.
 * - Definitions: Sz3NativeRawZstdCompressor, Sz3NativeRawZstdDecompressor,
 *   EmitSz3NativeRawZstdCompressor64.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.formats.zstd.{
  ZstdRawFrameDecodeConfig,
  ZstdRawFrameDecoder,
  ZstdRawFrameEncoder
}
import modularhwcomp.infrastructure.SynchronousByteStore
import modularhwcomp.protocol._

/**
  * Complete selected SZ3 integer profile with an in-RTL Zstandard boundary.
  *
  * The established interpolation, quantization, unpredictable-value, Huffman,
  * staged-record, and outer-file controllers are unchanged. This wrapper
  * replaces only the former external Zstd request/response service with the
  * reusable RFC 8878 single-segment raw-block encoder. The resulting `.sz`
  * payload is accepted by libzstd, but the Zstd stage is intentionally a raw
  * interoperable subset rather than the reference level-3 tokenization.
  */
class Sz3NativeRawZstdCompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxStagedBytes: Int = 8192,
    val moduleId: Int = 484,
    val useExplicitMemories: Boolean = true
) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(maxStagedBytes >= 128 && maxStagedBytes <= 131072)

  private val maxZstdBytes = maxStagedBytes + 16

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
    useSynchronousReconstructedBuffer = true,
    useExplicitBlockRamReconstructedBuffer = useExplicitMemories,
    useExplicitBlockRamEntropyByteStorage = useExplicitMemories,
    useExplicitBlockRamEntropySymbolStorage = useExplicitMemories
  ))

  private val frameCountBits = log2Ceil(maxZstdBytes + 1)
  val backendResetReg = RegInit(false.B)
  backendResetReg := false.B
  val backendReset =
    reset.asBool || backendResetReg || implementation.io.zstdAbort.valid
  private val zstd = withReset(backendReset) {
    Module(new ZstdRawFrameEncoder(maxStagedBytes))
  }
  private val compressedStore = withReset(backendReset) {
    Module(new SynchronousByteStore(
      maxBytes = maxZstdBytes,
      tagBits = 1,
      responseDepth = 3
    ))
  }

  val activeReg = RegInit(false.B)
  val descriptorSeenReg = RegInit(false.B)
  val frameCompleteReg = RegInit(false.B)
  val completionSentReg = RegInit(false.B)
  val descriptorReg = Reg(new Sz3ExternalZstdDescriptor(
    maxStagedBytes, maxZstdBytes))
  val collectCountReg = RegInit(0.U(frameCountBits.W))
  val readIssueCountReg = RegInit(0.U(frameCountBits.W))
  val replayCountReg = RegInit(0.U(frameCountBits.W))

  implementation.io.cfg <> io.cfg
  implementation.io.in <> io.in
  io.out <> implementation.io.out
  io.result <> implementation.io.result

  zstd.io.cfg.valid :=
    implementation.io.zstdRequest.valid && !activeReg
  zstd.io.cfg.bits.frameId := implementation.io.zstdRequest.bits.frameId
  zstd.io.cfg.bits.byteCount :=
    implementation.io.zstdRequest.bits.stagedByteCount
  implementation.io.zstdRequest.ready :=
    !activeReg && zstd.io.cfg.ready

  zstd.io.in.valid := activeReg && implementation.io.zstdInput.valid
  zstd.io.in.bits := implementation.io.zstdInput.bits
  implementation.io.zstdInput.ready := activeReg && zstd.io.in.ready

  zstd.io.descriptor.ready := activeReg && !descriptorSeenReg

  compressedStore.io.write.valid := activeReg && zstd.io.out.valid
  compressedStore.io.write.bits.address := collectCountReg
  compressedStore.io.write.bits.data := zstd.io.out.bits.data
  zstd.io.out.ready := activeReg && compressedStore.io.write.ready

  implementation.io.zstdResponse.valid :=
    activeReg && descriptorSeenReg && frameCompleteReg &&
      !completionSentReg
  implementation.io.zstdResponse.bits.descriptor := descriptorReg
  implementation.io.zstdResponse.bits.status := StreamStatus.Success

  val replayEnabled = activeReg && completionSentReg
  compressedStore.io.read.valid :=
    replayEnabled && readIssueCountReg < descriptorReg.compressedByteCount
  compressedStore.io.read.bits.address := readIssueCountReg
  compressedStore.io.read.bits.tag := 0.U

  implementation.io.zstdOutput.valid :=
    replayEnabled && compressedStore.io.out.valid
  implementation.io.zstdOutput.bits.data :=
    compressedStore.io.out.bits.data
  implementation.io.zstdOutput.bits.nBytes := 1.U
  implementation.io.zstdOutput.bits.frameStart := replayCountReg === 0.U
  implementation.io.zstdOutput.bits.frameEnd :=
    replayCountReg + 1.U === descriptorReg.compressedByteCount
  compressedStore.io.out.ready :=
    replayEnabled && implementation.io.zstdOutput.ready

  when(implementation.io.zstdRequest.fire) {
    activeReg := true.B
    descriptorSeenReg := false.B
    frameCompleteReg := false.B
    completionSentReg := false.B
    collectCountReg := 0.U
    readIssueCountReg := 0.U
    replayCountReg := 0.U
  }
  when(zstd.io.descriptor.fire) {
    descriptorReg.frameId := zstd.io.descriptor.bits.frameId
    descriptorReg.stagedByteCount :=
      zstd.io.descriptor.bits.uncompressedByteCount
    descriptorReg.compressedByteCount :=
      zstd.io.descriptor.bits.frameByteCount
    descriptorSeenReg := true.B
  }
  when(compressedStore.io.write.fire) {
    val next = collectCountReg + 1.U
    collectCountReg := next
    when(zstd.io.out.bits.frameEnd) {
      assert(descriptorSeenReg,
        "native Zstd descriptor must precede its final byte")
      assert(next === descriptorReg.compressedByteCount,
        "native Zstd frame byte count must match its descriptor")
      frameCompleteReg := true.B
    }
  }
  when(implementation.io.zstdResponse.fire) {
    completionSentReg := true.B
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

  // The staged producer is the only encoder input; a violation indicates an
  // internal contract bug rather than an externally recoverable transaction.
  when(zstd.io.error.valid) {
    assert(false.B, "trusted SZ3 staged bytes violated native Zstd framing")
  }
}

/**
  * Complete validating inverse of [[Sz3NativeRawZstdCompressor]].
  *
  * The outer SZ3 reader must consume the complete Zstandard section before it
  * can reach the saved configuration tail. Decoded staged bytes therefore use
  * the reusable synchronous byte store: collect after header validation, then
  * replay only after the outer and inner metadata agree. No wide frame record
  * or external software service is present in the hardware data path.
  */
class Sz3NativeRawZstdDecompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxStagedBytes: Int = 8192,
    val moduleId: Int = 485,
    val useExplicitMemories: Boolean = true
) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(maxStagedBytes >= 128 && maxStagedBytes <= 131072)

  private val maxZstdBytes = maxStagedBytes + 16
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
    useIncrementalTreeValidation = true
  ))

  val backendResetReg = RegInit(false.B)
  backendResetReg := false.B
  val backendReset =
    reset.asBool || backendResetReg || implementation.io.zstdAbort.valid
  private val zstd = withReset(backendReset) {
    Module(new ZstdRawFrameDecoder(maxStagedBytes))
  }
  private val stagedStore = withReset(backendReset) {
    Module(new SynchronousByteStore(
      maxBytes = maxStagedBytes,
      tagBits = 1,
      responseDepth = 3
    ))
  }

  val activeReg = RegInit(false.B)
  val descriptorSeenReg = RegInit(false.B)
  val compressedDoneReg = RegInit(false.B)
  val collectionDoneReg = RegInit(false.B)
  val completionSentReg = RegInit(false.B)
  val failureReg = RegInit(false.B)
  val failureStatusReg = RegInit(StreamStatus.MalformedStream)
  val requestReg = Reg(new Sz3ExternalZstdDescriptor(
    maxStagedBytes, maxZstdBytes))
  val collectCountReg = RegInit(0.U(stagedCountBits.W))
  val readIssueCountReg = RegInit(0.U(stagedCountBits.W))
  val replayCountReg = RegInit(0.U(stagedCountBits.W))

  implementation.io.cfg <> io.cfg
  implementation.io.in <> io.in
  io.out <> implementation.io.out
  io.result <> implementation.io.result

  zstd.io.cfg.valid :=
    implementation.io.zstdRequest.valid && !activeReg
  zstd.io.cfg.bits.frameId := implementation.io.zstdRequest.bits.frameId
  zstd.io.cfg.bits.expectedByteCount :=
    implementation.io.zstdRequest.bits.stagedByteCount
  zstd.io.cfg.bits.frameByteCount :=
    implementation.io.zstdRequest.bits.compressedByteCount
  implementation.io.zstdRequest.ready :=
    !activeReg && zstd.io.cfg.ready

  zstd.io.in.valid := implementation.io.zstdInput.valid
  zstd.io.in.bits := implementation.io.zstdInput.bits
  implementation.io.zstdInput.ready := zstd.io.in.ready

  zstd.io.descriptor.ready := activeReg && !descriptorSeenReg

  stagedStore.io.write.valid :=
    activeReg && !failureReg && zstd.io.out.valid
  stagedStore.io.write.bits.address := collectCountReg
  stagedStore.io.write.bits.data := zstd.io.out.bits.data
  zstd.io.out.ready :=
    activeReg && !failureReg && stagedStore.io.write.ready

  val successReady =
    descriptorSeenReg && compressedDoneReg && collectionDoneReg
  implementation.io.zstdResponse.valid :=
    activeReg && !completionSentReg &&
      Mux(failureReg, compressedDoneReg, successReady)
  implementation.io.zstdResponse.bits.descriptor := requestReg
  implementation.io.zstdResponse.bits.status :=
    Mux(failureReg, failureStatusReg, StreamStatus.Success)

  val replayEnabled =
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
    descriptorSeenReg := false.B
    compressedDoneReg := false.B
    collectionDoneReg := false.B
    completionSentReg := false.B
    failureReg := false.B
    requestReg := implementation.io.zstdRequest.bits
    collectCountReg := 0.U
    readIssueCountReg := 0.U
    replayCountReg := 0.U
  }
  when(zstd.io.descriptor.fire) {
    descriptorSeenReg := true.B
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
  when(zstd.io.error.valid) {
    failureReg := true.B
    failureStatusReg := zstd.io.error.bits
  }
  when(implementation.io.zstdResponse.fire) {
    completionSentReg := true.B
    when(failureReg) {
      activeReg := false.B
      backendResetReg := true.B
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

object EmitSz3NativeRawZstdCompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3NativeRawZstdCompressor(64),
    Array("--target-dir", "build/sz3_native_raw_zstd_compressor_64")
  )
}

object EmitSz3NativeRawZstdDecompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3NativeRawZstdDecompressor(64),
    Array("--target-dir", "build/sz3_native_raw_zstd_decompressor_64")
  )
}
