/*
 * ReMoZ | peh | PredictiveEscapeHuffmanOnlyCompressorAddressed
 *
 * - Inputs: cfg (PredictiveEscapeCodecConfig), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{BytePacker, DecoupledFork2}
import modularhwcomp.families.predictiveescapehuffman._
import modularhwcomp.formats.predictiveescapehuffman._
import modularhwcomp.protocol._

/**
  * Complete PEH1 forward baseline that always emits the Huffman representation.
  *
  * This is a deliberately narrow paper baseline, not a replacement for the
  * adaptive production compressor. It reuses the production mapper, addressed
  * mapped-frame store, shared Huffman artifact scheduler, header builder,
  * Huffman payload assembler, file framing, and byte packing. Raw-sample
  * retention, raw and fixed payload serializers, and the adaptive candidate
  * selector are structurally absent.
  *
  * The serialized bytes remain ordinary mode-2 PEH1 bytes, so the existing
  * strict PEH1 inverse consumes them unchanged. Forcing Huffman can increase
  * the file size on escape-heavy or high-entropy frames; that tradeoff is the
  * purpose of this controlled baseline.
  */
class PredictiveEscapeHuffmanOnlyCompressorAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val outBytes: Int = 1,
    val moduleId: Int = 723,
    val useExplicitBlockRam: Boolean = true,
    val mapperQuotientBitsPerCycle: Int = 3,
    val registerArtifactCodebookWrites: Boolean = true,
    val useDenseCounterHistogram: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= math.max(1, maxCodeEntries - 1))
  require(maxCodeBits <= 127)
  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val MappedMetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val ArtifactMetadataBits = 32
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val NodeCountBits = log2Ceil(2 * maxCodeEntries)
  private val SampleBytes = sampleBits / 8
  private val MaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new PredictiveEscapeCodecConfig(maxFrameSamples, sampleBits)
    ))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val resetChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || resetChildrenReg
  private val mapper = withReset(childReset) {
    Module(new PredictiveEscapeMapperIterative(
      sampleBits,
      signedData,
      maxFrameSamples,
      mapperQuotientBitsPerCycle
    ))
  }
  private val mappedStore = withReset(childReset) {
    Module(new PredictiveEscapeFrameStoreAddressed(
      sampleBits,
      signedData,
      maxFrameSamples,
      useExplicitBlockRam
    ))
  }
  private val mappedReplay = withReset(childReset) {
    Module(new PredictiveEscapeMappedSymbolReplayAddressed(
      maxFrameSamples,
      MappedMetadataBits
    ))
  }
  private val artifacts = withReset(childReset) {
    Module(new PredictiveEscapeHuffmanArtifactScheduler(
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits,
      ArtifactMetadataBits,
      useExplicitBlockRam,
      validateTreeTraversal = false,
      validateCodebook = false,
      registerCodebookWrites = registerArtifactCodebookWrites,
      deriveMetadataFromZeroSymbol = true,
      useDenseCounterHistogram = useDenseCounterHistogram
    ))
  }
  private val headerBuilder = withReset(childReset) {
    Module(new PredictiveEscapeHeaderBuilderAddressed(
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits
    ))
  }
  private val huffmanPayload = withReset(childReset) {
    Module(new PredictiveEscapeHuffmanPayloadAssemblerAddressed(
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits,
      validateHeaderInput = false
    ))
  }
  private val fileAssembler = withReset(childReset) {
    Module(new PredictiveEscapeFileAssembler(
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits,
      validateHeaderInput = false,
      validatePayloadMarkers = true
    ))
  }
  private val bytePacker = withReset(childReset) {
    Module(new BytePacker(outBytes))
  }
  private val mappingHistogramFork = withReset(childReset) {
    Module(new DecoupledFork2(new DenseSideAtom(7, sampleBits)))
  }

  mappingHistogramFork.io.in <> mapper.io.out
  mappedStore.io.in <> mappingHistogramFork.io.first
  artifacts.io.in.valid := mappingHistogramFork.io.second.valid
  artifacts.io.in.bits.symbol :=
    mappingHistogramFork.io.second.bits.denseData
  artifacts.io.in.bits.frameStart :=
    mappingHistogramFork.io.second.bits.frameStart
  artifacts.io.in.bits.frameEnd :=
    mappingHistogramFork.io.second.bits.frameEnd
  mappingHistogramFork.io.second.ready := artifacts.io.in.ready

  huffmanPayload.io.cfg <> fileAssembler.io.huffmanConfig
  fileAssembler.io.huffman <> huffmanPayload.io.out
  huffmanPayload.io.treeBytes <> artifacts.io.treeBytes
  huffmanPayload.io.entropyBytes <> artifacts.io.entropyBytes
  bytePacker.io.in <> fileAssembler.io.out

  // The shared file-framing module retains one interface for each PEH1 mode.
  // Only its mode-2 port is live in this composition; no raw/fixed serializer
  // or raw-sample store is instantiated behind the tied-off ports.
  fileAssembler.io.rawConfig.ready := false.B
  fileAssembler.io.fixedConfig.ready := false.B
  fileAssembler.io.raw.valid := false.B
  fileAssembler.io.raw.bits := 0.U.asTypeOf(new ByteBeat(1))
  fileAssembler.io.fixed.valid := false.B
  fileAssembler.io.fixed.bits := 0.U.asTypeOf(new ByteBeat(1))

  private val Seq(
    sIdle,
    sConfigure,
    sInput,
    sWaitStore,
    sArtifacts,
    sHeader,
    sFile,
    sRelease
  ) = Enum(8)
  private val stateReg = RegInit(sIdle)
  private val activeReg = RegInit(false.B)
  private val configReg = Reg(new PredictiveEscapeCodecConfig(
    maxFrameSamples,
    sampleBits
  ))
  private val mappedDescriptorReg = Reg(new DenseSideFrameMetadata(
    maxFrameSamples,
    maxFrameSamples,
    16,
    MappedMetadataBits
  ))
  private val mappedDescriptorHeldReg = RegInit(false.B)
  private val artifactDescriptorReg = Reg(
    new SparseHuffmanArtifactDescriptor(
      7,
      maxFrameSamples,
      maxCodeEntries,
      ArtifactMetadataBits,
      16
    )
  )
  private val artifactDescriptorHeldReg = RegInit(false.B)
  private val entropyReg = Reg(new SparseHuffmanEntropyBitCountResult(
    maxFrameSamples,
    maxCodeEntries,
    maxCodeBits,
    16
  ))
  private val entropyHeldReg = RegInit(false.B)
  private val decisionReg = Reg(new PredictiveEscapeCandidateDecision(
    maxFrameSamples,
    maxCodeEntries,
    maxCodeBits
  ))

  private val resultReg = Reg(new FrameResult(1))
  private val resultValidReg = RegInit(false.B)
  private val inputItemsReg = RegInit(0.U(64.W))
  private val outputBytesReg = RegInit(0.U(64.W))

  private val mapperConfigPendingReg = RegInit(false.B)
  private val mappedConfigPendingReg = RegInit(false.B)
  private val headerConfigPendingReg = RegInit(false.B)
  private val artifactConfigPendingReg = RegInit(false.B)
  private val headerDecisionPendingReg = RegInit(false.B)
  private val huffmanPayloadDescriptorPendingReg = RegInit(false.B)
  private val replayDescriptorPendingReg = RegInit(false.B)
  private val artifactReusePendingReg = RegInit(false.B)
  private val mappedReleasePendingReg = RegInit(false.B)
  private val artifactReleasePendingReg = RegInit(false.B)

  private val semanticConfig = Wire(new PredictiveEscapeConfig(
    maxFrameSamples,
    sampleBits
  ))
  semanticConfig.frameId := configReg.frame.frameId
  semanticConfig.sampleCount :=
    configReg.frame.sourceItemCount(CountBits - 1, 0)
  semanticConfig.errorBound := configReg.errorBound
  semanticConfig.restartInterval := configReg.restartInterval

  mapper.io.config.valid := mapperConfigPendingReg
  mapper.io.config.bits := semanticConfig
  mappedStore.io.config.valid := mappedConfigPendingReg
  mappedStore.io.config.bits := semanticConfig
  headerBuilder.io.config.valid := headerConfigPendingReg
  headerBuilder.io.config.bits := semanticConfig
  artifacts.io.cfg.valid := artifactConfigPendingReg
  artifacts.io.cfg.bits.frameId := configReg.frame.frameId
  artifacts.io.cfg.bits.symbolCount :=
    configReg.frame.sourceItemCount(CountBits - 1, 0)
  artifacts.io.cfg.bits.metadata := 0.U

  when(mapper.io.config.fire) { mapperConfigPendingReg := false.B }
  when(mappedStore.io.config.fire) { mappedConfigPendingReg := false.B }
  when(headerBuilder.io.config.fire) { headerConfigPendingReg := false.B }
  when(artifacts.io.cfg.fire) { artifactConfigPendingReg := false.B }

  private val allConfigLaunchesComplete =
    (!mapperConfigPendingReg || mapper.io.config.fire) &&
      (!mappedConfigPendingReg || mappedStore.io.config.fire) &&
      (!headerConfigPendingReg || headerBuilder.io.config.fire) &&
      (!artifactConfigPendingReg || artifacts.io.cfg.fire)

  mappedStore.io.descriptor.ready :=
    activeReg && !mappedDescriptorHeldReg
  when(mappedStore.io.descriptor.fire) {
    mappedDescriptorReg := mappedStore.io.descriptor.bits
    mappedDescriptorHeldReg := true.B
  }
  artifacts.io.artifact.ready :=
    activeReg && !artifactDescriptorHeldReg
  when(artifacts.io.artifact.fire) {
    artifactDescriptorReg := artifacts.io.artifact.bits
    artifactDescriptorHeldReg := true.B
  }
  artifacts.io.entropy.ready := activeReg && !entropyHeldReg
  when(artifacts.io.entropy.fire) {
    entropyReg := artifacts.io.entropy.bits
    entropyHeldReg := true.B
  }

  private val artifactSideCount =
    artifactDescriptorReg.metadata(CountBits - 1, 0)
  private val expectedNodeCount =
    (artifactDescriptorReg.entryCount << 1) - 1.U
  private val maxEntropyBits =
    artifactDescriptorReg.symbolCount.pad(32) * maxCodeBits.U
  private val artifactPairMalformed =
    artifactDescriptorReg.frameId =/= entropyReg.frameId ||
      artifactDescriptorReg.frameId =/= mappedDescriptorReg.frameId ||
      artifactDescriptorReg.frameId =/= configReg.frame.frameId ||
      artifactDescriptorReg.symbolCount =/= entropyReg.symbolCount ||
      artifactDescriptorReg.symbolCount =/= mappedDescriptorReg.denseCount ||
      artifactDescriptorReg.entryCount =/= entropyReg.entryCount ||
      artifactDescriptorReg.symbolCount === 0.U ||
      artifactDescriptorReg.symbolCount > maxFrameSamples.U ||
      artifactDescriptorReg.entryCount === 0.U ||
      artifactDescriptorReg.entryCount > maxCodeEntries.U ||
      artifactDescriptorReg.entryCount > artifactDescriptorReg.symbolCount ||
      artifactDescriptorReg.nodeCount =/= expectedNodeCount ||
      artifactDescriptorReg.rootIndex.pad(NodeCountBits) + 1.U =/=
        artifactDescriptorReg.nodeCount ||
      artifactSideCount =/= mappedDescriptorReg.sideCount ||
      artifactSideCount > artifactDescriptorReg.symbolCount ||
      entropyReg.bitCount < artifactDescriptorReg.symbolCount ||
      entropyReg.bitCount.pad(32) > maxEntropyBits

  private val treeBytesWide =
    artifactDescriptorReg.entryCount.pad(32) * 3.U - 1.U
  private val entropyBytesWide =
    (entropyReg.bitCount.pad(32) + 7.U) >> 3
  private val sideBytesWide =
    artifactSideCount.pad(32) * SampleBytes.U
  private val huffmanBytesWide =
    treeBytesWide + entropyBytesWide + sideBytesWide

  private val artifactsReady = stateReg === sArtifacts &&
    mappedDescriptorHeldReg && artifactDescriptorHeldReg && entropyHeldReg

  headerBuilder.io.decision.valid :=
    stateReg === sHeader && headerDecisionPendingReg
  headerBuilder.io.decision.bits := decisionReg
  when(headerBuilder.io.decision.fire) {
    headerDecisionPendingReg := false.B
  }
  fileAssembler.io.header.valid :=
    stateReg === sHeader && headerBuilder.io.out.valid
  fileAssembler.io.header.bits := headerBuilder.io.out.bits
  headerBuilder.io.out.ready :=
    stateReg === sHeader && fileAssembler.io.header.ready
  when(fileAssembler.io.header.fire) {
    stateReg := sFile
  }

  huffmanPayload.io.descriptor.valid :=
    huffmanPayloadDescriptorPendingReg
  huffmanPayload.io.descriptor.bits := mappedDescriptorReg
  when(fileAssembler.io.huffmanConfig.fire) {
    huffmanPayloadDescriptorPendingReg := true.B
  }
  when(huffmanPayload.io.descriptor.fire) {
    huffmanPayloadDescriptorPendingReg := false.B
    replayDescriptorPendingReg := true.B
    artifactReusePendingReg := true.B
  }

  mappedReplay.io.descriptor.valid :=
    stateReg === sFile && replayDescriptorPendingReg
  mappedReplay.io.descriptor.bits := mappedDescriptorReg
  when(mappedReplay.io.descriptor.fire) {
    replayDescriptorPendingReg := false.B
  }
  artifacts.io.reuse.valid :=
    stateReg === sFile && artifactReusePendingReg
  artifacts.io.reuse.bits.frameId := configReg.frame.frameId
  artifacts.io.reuse.bits.encode := true.B
  when(artifacts.io.reuse.fire) {
    artifactReusePendingReg := false.B
  }
  artifacts.io.symbols.valid :=
    stateReg === sFile && mappedReplay.io.out.valid
  artifacts.io.symbols.bits := mappedReplay.io.out.bits
  mappedReplay.io.out.ready :=
    stateReg === sFile && artifacts.io.symbols.ready

  mappedStore.io.denseRead <> mappedReplay.io.denseRead
  mappedReplay.io.denseIn <> mappedStore.io.denseOut
  mappedStore.io.sideRead <> huffmanPayload.io.sideRead
  huffmanPayload.io.sideIn <> mappedStore.io.sideOut

  mappedStore.io.release.valid := mappedReleasePendingReg
  mappedStore.io.release.bits := configReg.frame.frameId
  artifacts.io.release.valid := artifactReleasePendingReg
  artifacts.io.release.bits := configReg.frame.frameId
  when(mappedStore.io.release.fire) { mappedReleasePendingReg := false.B }
  when(artifacts.io.release.fire) { artifactReleasePendingReg := false.B }

  io.cfg.ready := stateReg === sIdle && !activeReg &&
    !resultValidReg && !resetChildrenReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  private val configuredCount = configReg.frame.sourceItemCount
  private val nextInputItems = inputItemsReg + 1.U
  private val inputMalformed = stateReg === sInput && io.in.valid && (
    io.in.bits.nSamples =/= 1.U ||
      io.in.bits.frameStart =/= (inputItemsReg === 0.U) ||
      nextInputItems > configuredCount ||
      io.in.bits.frameEnd =/= (nextInputItems === configuredCount)
  )
  mapper.io.in.valid :=
    stateReg === sInput && io.in.valid && !inputMalformed
  mapper.io.in.bits := io.in.bits
  io.in.ready := stateReg === sInput && Mux(
    inputMalformed,
    true.B,
    mapper.io.in.ready
  )

  io.out.valid := bytePacker.io.out.valid && activeReg
  io.out.bits := bytePacker.io.out.bits
  bytePacker.io.out.ready := io.out.ready && activeReg

  private def clearTransaction(): Unit = {
    mappedDescriptorHeldReg := false.B
    artifactDescriptorHeldReg := false.B
    entropyHeldReg := false.B
    mapperConfigPendingReg := false.B
    mappedConfigPendingReg := false.B
    headerConfigPendingReg := false.B
    artifactConfigPendingReg := false.B
    headerDecisionPendingReg := false.B
    huffmanPayloadDescriptorPendingReg := false.B
    replayDescriptorPendingReg := false.B
    artifactReusePendingReg := false.B
    mappedReleasePendingReg := false.B
    artifactReleasePendingReg := false.B
  }

  private def publishResult(status: StreamStatus.Type): Unit = {
    resultReg.frameId := configReg.frame.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItemsReg
    resultReg.outputItems(0) := outputBytesReg
    resultReg.outputBytes(0) := outputBytesReg
    resultReg.blockCount := 0.U
    resultValidReg := true.B
  }

  private def terminate(status: StreamStatus.Type): Unit = {
    activeReg := false.B
    stateReg := sIdle
    resetChildrenReg := true.B
    clearTransaction()
    publishResult(status)
  }

  resetChildrenReg := false.B
  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.frame.inputCountKnown &&
        io.cfg.bits.frame.sourceCountKnown &&
        io.cfg.bits.frame.inputItemCount ===
          io.cfg.bits.frame.sourceItemCount &&
        io.cfg.bits.frame.sourceItemCount =/= 0.U &&
        io.cfg.bits.frame.sourceItemCount <= maxFrameSamples.U &&
        io.cfg.bits.frame.elementBits === sampleBits.U &&
        io.cfg.bits.frame.signedData === signedData.B &&
        io.cfg.bits.frame.flags === 0.U &&
        io.cfg.bits.errorBound =/= 0.U &&
        io.cfg.bits.errorBound <= MaxError.U(32.W) &&
        io.cfg.bits.restartInterval =/= 0.U &&
        io.cfg.bits.restartInterval <= io.cfg.bits.frame.sourceItemCount

    configReg := io.cfg.bits
    inputItemsReg := 0.U
    outputBytesReg := 0.U
    clearTransaction()
    when(supported) {
      activeReg := true.B
      mapperConfigPendingReg := true.B
      mappedConfigPendingReg := true.B
      headerConfigPendingReg := true.B
      artifactConfigPendingReg := true.B
      stateReg := sConfigure
    }.otherwise {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frame.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  when(stateReg === sConfigure && allConfigLaunchesComplete) {
    stateReg := sInput
  }
  when(io.in.fire) {
    when(inputMalformed) {
      terminate(StreamStatus.ProtocolViolation)
    }.otherwise {
      inputItemsReg := nextInputItems
      when(io.in.bits.frameEnd) {
        stateReg := sWaitStore
      }
    }
  }
  when(stateReg === sWaitStore && mappedDescriptorHeldReg) {
    stateReg := sArtifacts
  }
  when(artifactsReady) {
    when(artifactPairMalformed) {
      terminate(StreamStatus.ProtocolViolation)
    }.otherwise {
      decisionReg.frameId := artifactDescriptorReg.frameId
      decisionReg.mode := PredictiveEscapeMode.huffman
      decisionReg.sampleCount := artifactDescriptorReg.symbolCount
      decisionReg.sideCount := artifactSideCount
      decisionReg.leafCount := artifactDescriptorReg.entryCount
      decisionReg.treeByteCount := treeBytesWide(15, 0)
      decisionReg.entropyBitCount := entropyReg.bitCount
      decisionReg.rawPayloadBytes := 0.U
      decisionReg.fixedPayloadBytes := 0.U
      decisionReg.huffmanPayloadBytes := huffmanBytesWide(31, 0)
      decisionReg.selectedPayloadBytes := huffmanBytesWide(31, 0)
      headerDecisionPendingReg := true.B
      stateReg := sHeader
    }
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      mappedReleasePendingReg := true.B
      artifactReleasePendingReg := true.B
      stateReg := sRelease
    }
  }

  private val releasesComplete =
    (!mappedReleasePendingReg || mappedStore.io.release.fire) &&
      (!artifactReleasePendingReg || artifacts.io.release.fire)
  when(stateReg === sRelease && releasesComplete) {
    activeReg := false.B
    stateReg := sIdle
    mappedDescriptorHeldReg := false.B
    artifactDescriptorHeldReg := false.B
    entropyHeldReg := false.B
    publishResult(StreamStatus.Success)
  }

  private val childErrors = Seq(
    mapper.io.error,
    mappedStore.io.error,
    mappedReplay.io.error,
    artifacts.io.error,
    headerBuilder.io.error,
    huffmanPayload.io.error,
    fileAssembler.io.error
  )
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits)
  )
  private val childErrorPendingReg = RegInit(false.B)
  private val childErrorStatusReg = RegInit(StreamStatus.InternalError)
  when(activeReg && childError && !childErrorPendingReg) {
    childErrorPendingReg := true.B
    childErrorStatusReg := childErrorStatus
  }
  when(activeReg && childErrorPendingReg) {
    childErrorPendingReg := false.B
    terminate(childErrorStatusReg)
  }
  when(io.cfg.fire) {
    childErrorPendingReg := false.B
  }
}

/** Emits the 4,096-sample UInt16 clean Huffman-only PEH1 forward baseline. */
object EmitPredictiveEscapeHuffmanOnlyCompressorAddressedUInt16_4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanOnlyCompressorAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      outBytes = 1,
      useExplicitBlockRam = true,
      mapperQuotientBitsPerCycle = 3,
      registerArtifactCodebookWrites = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_only_compressor_addressed_uint16_4096"
    )
  )
}
