/*
 * ReMoZ | peh | PredictiveEscapeHuffmanCompressorAddressed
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

/** Stable identifiers for the optional addressed PEH1 characterization view. */
object PredictiveEscapeHuffmanCompressorAddressedPhase {
  final val Idle = 0
  final val Configure = 1
  final val InputMappingAndStorage = 2
  final val StoreFinalize = 3
  final val ArtifactReplay = 4
  final val ArtifactBuild = 5
  final val EntropyAndSelection = 6
  final val HeaderBuild = 7
  final val FileHeader = 8
  final val RawPayload = 9
  final val FixedPayload = 10
  final val HuffmanTree = 11
  final val HuffmanEntropy = 12
  final val HuffmanSide = 13
  final val OutputDrain = 14
  final val Release = 15
  final val Result = 16
  final val Count = 17
  final val Width = 5

  val Names: Vector[String] = Vector(
    "idle",
    "configure",
    "input_mapping_storage",
    "store_finalize",
    "artifact_replay",
    "artifact_build",
    "entropy_selection",
    "header_build",
    "file_header",
    "raw_payload",
    "fixed_payload",
    "huffman_tree",
    "huffman_entropy",
    "huffman_side",
    "output_drain",
    "release",
    "result"
  )
}

/**
  * Production PEH1 compressor with addressed frame and artifact ownership.
  *
  * The correctness compressor remains the byte oracle. This composition keeps
  * the same mapper, exact raw/fixed/Huffman cost policy, PEH1 header, and file
  * bytes while replacing every frame-wide retained record with explicit-memory
  * stores plus scalar descriptors. The selected production recipe atomically
  * broadcasts each mapped atom to the mapped store and sparse histogram, so
  * artifact counting overlaps mapping. The default-off reference recipe keeps
  * the older mapped-frame histogram replay for controlled comparisons. Only a
  * Huffman winner replays mapped symbols through the retained codebook for
  * prefix encoding. Raw, fixed, and Huffman payloads read
  * their selected store directly and all three stores release atomically after
  * the globally framed output has drained.
  */
class PredictiveEscapeHuffmanCompressorAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val outBytes: Int = 1,
    val moduleId: Int = 721,
    val useExplicitBlockRam: Boolean = true,
    val exposeCharacterization: Boolean = false,
    val mapperQuotientBitsPerCycle: Int = 2,
    val registerArtifactCodebookWrites: Boolean = false,
    val overlapArtifactHistogramWithMapping: Boolean = false,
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

  // This opt-in output and its two bookkeeping registers are absent from all
  // production emitters. They observe existing handshakes only; they cannot
  // change PEH1 bytes, ready/valid behavior, storage, or the routed top IO.
  val characterizationPhase = if (exposeCharacterization) {
    Some(IO(Output(UInt(
      PredictiveEscapeHuffmanCompressorAddressedPhase.Width.W))))
  } else None

  private val resetChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || resetChildrenReg
  private val rawStore = withReset(childReset) {
    Module(new PredictiveEscapeRawFrameStoreAddressed(
      sampleBits,
      signedData,
      maxFrameSamples,
      useExplicitBlockRam
    ))
  }
  private val mapper = withReset(childReset) {
    Module(new PredictiveEscapeMapperIterative(
      sampleBits, signedData, maxFrameSamples,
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
      maxFrameSamples, MappedMetadataBits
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
      deriveMetadataFromZeroSymbol = overlapArtifactHistogramWithMapping,
      useDenseCounterHistogram = useDenseCounterHistogram
    ))
  }
  private val selector = withReset(childReset) {
    Module(new PredictiveEscapeCandidateSelectorAddressed(
      sampleBits,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits,
      ArtifactMetadataBits,
      frameIdBits = 16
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
  private val rawPayload = withReset(childReset) {
    Module(new PredictiveEscapeRawPayloadSerializerAddressed(
      sampleBits,
      signedData,
      maxFrameSamples,
      validateHeaderInput = false
    ))
  }
  private val fixedPayload = withReset(childReset) {
    Module(new PredictiveEscapeFixedPayloadSerializerAddressed(
      sampleBits,
      signedData,
      maxFrameSamples,
      validateHeaderInput = false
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

  private val mappingHistogramFork =
    if (overlapArtifactHistogramWithMapping) {
      Some(withReset(childReset) {
        Module(new DecoupledFork2(new DenseSideAtom(7, sampleBits)))
      })
    } else None
  mappingHistogramFork match {
    case Some(fork) =>
      fork.io.in <> mapper.io.out
      mappedStore.io.in <> fork.io.first
    case None =>
      mappedStore.io.in <> mapper.io.out
  }
  selector.io.descriptor <> artifacts.io.artifact
  selector.io.entropy <> artifacts.io.entropy
  rawPayload.io.cfg <> fileAssembler.io.rawConfig
  fixedPayload.io.cfg <> fileAssembler.io.fixedConfig
  huffmanPayload.io.cfg <> fileAssembler.io.huffmanConfig
  fileAssembler.io.raw <> rawPayload.io.out
  fileAssembler.io.fixed <> fixedPayload.io.out
  fileAssembler.io.huffman <> huffmanPayload.io.out
  huffmanPayload.io.treeBytes <> artifacts.io.treeBytes
  huffmanPayload.io.entropyBytes <> artifacts.io.entropyBytes
  bytePacker.io.in <> fileAssembler.io.out

  private val Seq(
    sIdle,
    sConfigure,
    sInput,
    sWaitStores,
    sArtifacts,
    sHeader,
    sFile,
    sRelease
  ) = Enum(8)
  private val stateReg = RegInit(sIdle)
  private val characterizationArtifactDescriptorSeenReg =
    if (exposeCharacterization) Some(RegInit(false.B)) else None
  private val characterizationFilePhaseReg =
    if (exposeCharacterization) {
      Some(RegInit(
        PredictiveEscapeHuffmanCompressorAddressedPhase.FileHeader.U(
          PredictiveEscapeHuffmanCompressorAddressedPhase.Width.W
        )
      ))
    } else None
  private val activeReg = RegInit(false.B)
  private val configReg = Reg(new PredictiveEscapeCodecConfig(
    maxFrameSamples, sampleBits
  ))
  private val decisionReg = Reg(new PredictiveEscapeCandidateDecision(
    maxFrameSamples, maxCodeEntries, maxCodeBits
  ))
  private val decisionHeldReg = RegInit(false.B)
  private val rawDescriptorReg = Reg(new DenseSideFrameMetadata(
    maxFrameSamples, 2, 16, MappedMetadataBits
  ))
  private val mappedDescriptorReg = Reg(new DenseSideFrameMetadata(
    maxFrameSamples,
    maxFrameSamples,
    16,
    MappedMetadataBits
  ))
  private val rawDescriptorHeldReg = RegInit(false.B)
  private val mappedDescriptorHeldReg = RegInit(false.B)

  private val resultReg = Reg(new FrameResult(1))
  private val resultValidReg = RegInit(false.B)
  private val inputItemsReg = RegInit(0.U(64.W))
  private val outputBytesReg = RegInit(0.U(64.W))

  private val rawConfigPendingReg = RegInit(false.B)
  private val mapperConfigPendingReg = RegInit(false.B)
  private val mappedConfigPendingReg = RegInit(false.B)
  private val headerConfigPendingReg = RegInit(false.B)
  private val artifactConfigPendingReg = RegInit(false.B)
  private val replayDescriptorPendingReg = RegInit(false.B)
  private val headerDecisionPendingReg = RegInit(false.B)
  private val artifactReusePendingReg = RegInit(false.B)
  private val rawPayloadDescriptorPendingReg = RegInit(false.B)
  private val fixedPayloadDescriptorPendingReg = RegInit(false.B)
  private val huffmanPayloadDescriptorPendingReg = RegInit(false.B)

  private val rawReleasePendingReg = RegInit(false.B)
  private val mappedReleasePendingReg = RegInit(false.B)
  private val artifactReleasePendingReg = RegInit(false.B)

  private val sourceBeatReg = Reg(new SampleBeat(1, sampleBits))
  private val sourceBeatValidReg = RegInit(false.B)
  private val rawBeatPendingReg = RegInit(false.B)
  private val mapperBeatPendingReg = RegInit(false.B)

  private val semanticConfig = Wire(new PredictiveEscapeConfig(
    maxFrameSamples, sampleBits
  ))
  semanticConfig.frameId := configReg.frame.frameId
  semanticConfig.sampleCount :=
    configReg.frame.sourceItemCount(CountBits - 1, 0)
  semanticConfig.errorBound := configReg.errorBound
  semanticConfig.restartInterval := configReg.restartInterval

  rawStore.io.config.valid := rawConfigPendingReg
  rawStore.io.config.bits := semanticConfig
  mapper.io.config.valid := mapperConfigPendingReg
  mapper.io.config.bits := semanticConfig
  mappedStore.io.config.valid := mappedConfigPendingReg
  mappedStore.io.config.bits := semanticConfig
  headerBuilder.io.config.valid := headerConfigPendingReg
  headerBuilder.io.config.bits := semanticConfig

  when(rawStore.io.config.fire) { rawConfigPendingReg := false.B }
  when(mapper.io.config.fire) { mapperConfigPendingReg := false.B }
  when(mappedStore.io.config.fire) { mappedConfigPendingReg := false.B }
  when(headerBuilder.io.config.fire) { headerConfigPendingReg := false.B }

  private val artifactConfigLaunchComplete =
    if (overlapArtifactHistogramWithMapping)
      !artifactConfigPendingReg || artifacts.io.cfg.fire
    else true.B
  private val allConfigLaunchesComplete =
    (!rawConfigPendingReg || rawStore.io.config.fire) &&
      (!mapperConfigPendingReg || mapper.io.config.fire) &&
      (!mappedConfigPendingReg || mappedStore.io.config.fire) &&
      (!headerConfigPendingReg || headerBuilder.io.config.fire) &&
      artifactConfigLaunchComplete

  rawStore.io.in.valid := sourceBeatValidReg && rawBeatPendingReg
  rawStore.io.in.bits := sourceBeatReg
  mapper.io.in.valid := sourceBeatValidReg && mapperBeatPendingReg
  mapper.io.in.bits := sourceBeatReg
  when(rawStore.io.in.fire) { rawBeatPendingReg := false.B }
  when(mapper.io.in.fire) { mapperBeatPendingReg := false.B }
  private val sourceBeatComplete =
    (!rawBeatPendingReg || rawStore.io.in.fire) &&
      (!mapperBeatPendingReg || mapper.io.in.fire)

  rawStore.io.descriptor.ready :=
    activeReg && !rawDescriptorHeldReg
  mappedStore.io.descriptor.ready :=
    activeReg && !mappedDescriptorHeldReg
  when(rawStore.io.descriptor.fire) {
    rawDescriptorReg := rawStore.io.descriptor.bits
    rawDescriptorHeldReg := true.B
  }
  when(mappedStore.io.descriptor.fire) {
    mappedDescriptorReg := mappedStore.io.descriptor.bits
    mappedDescriptorHeldReg := true.B
  }

  private val artifactConfigState =
    if (overlapArtifactHistogramWithMapping) sConfigure else sArtifacts
  artifacts.io.cfg.valid := stateReg === artifactConfigState &&
    artifactConfigPendingReg
  artifacts.io.cfg.bits.frameId :=
    (if (overlapArtifactHistogramWithMapping)
      configReg.frame.frameId else mappedDescriptorReg.frameId)
  artifacts.io.cfg.bits.symbolCount :=
    (if (overlapArtifactHistogramWithMapping)
      configReg.frame.sourceItemCount(CountBits - 1, 0)
    else mappedDescriptorReg.denseCount)
  artifacts.io.cfg.bits.metadata :=
    (if (overlapArtifactHistogramWithMapping) 0.U(ArtifactMetadataBits.W)
    else mappedDescriptorReg.sideCount.pad(ArtifactMetadataBits))
  when(artifacts.io.cfg.fire) {
    artifactConfigPendingReg := false.B
  }

  mappedReplay.io.descriptor.valid :=
    replayDescriptorPendingReg &&
      (stateReg === sArtifacts ||
        (stateReg === sFile &&
          decisionReg.mode === PredictiveEscapeMode.huffman))
  mappedReplay.io.descriptor.bits := mappedDescriptorReg
  when(mappedReplay.io.descriptor.fire) {
    replayDescriptorPendingReg := false.B
  }

  characterizationArtifactDescriptorSeenReg.foreach { seen =>
    when(io.cfg.fire) { seen := false.B }
    when(artifacts.io.artifact.fire) { seen := true.B }
  }

  private val replayBuildPhase = stateReg === sArtifacts &&
    !overlapArtifactHistogramWithMapping.B
  private val replayEncodePhase = stateReg === sFile &&
    decisionReg.mode === PredictiveEscapeMode.huffman
  mappingHistogramFork match {
    case Some(fork) =>
      artifacts.io.in.valid := fork.io.second.valid
      artifacts.io.in.bits.symbol := fork.io.second.bits.denseData
      artifacts.io.in.bits.frameStart := fork.io.second.bits.frameStart
      artifacts.io.in.bits.frameEnd := fork.io.second.bits.frameEnd
      fork.io.second.ready := artifacts.io.in.ready
    case None =>
      artifacts.io.in.valid := replayBuildPhase && mappedReplay.io.out.valid
      artifacts.io.in.bits := mappedReplay.io.out.bits
  }
  artifacts.io.symbols.valid :=
    replayEncodePhase && mappedReplay.io.out.valid
  artifacts.io.symbols.bits := mappedReplay.io.out.bits
  mappedReplay.io.out.ready := Mux(
    replayBuildPhase,
    artifacts.io.in.ready,
    Mux(replayEncodePhase, artifacts.io.symbols.ready, false.B)
  )

  selector.io.out.ready := stateReg === sArtifacts && !decisionHeldReg
  when(selector.io.out.fire) {
    decisionReg := selector.io.out.bits
    decisionHeldReg := true.B
    headerDecisionPendingReg := true.B
    when(selector.io.out.bits.mode =/= PredictiveEscapeMode.huffman) {
      artifactReusePendingReg := true.B
    }
    stateReg := sHeader
  }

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

  artifacts.io.reuse.valid := artifactReusePendingReg &&
    (stateReg === sHeader || stateReg === sFile)
  artifacts.io.reuse.bits.frameId := configReg.frame.frameId
  artifacts.io.reuse.bits.encode :=
    decisionReg.mode === PredictiveEscapeMode.huffman
  when(artifacts.io.reuse.fire) {
    artifactReusePendingReg := false.B
  }

  rawPayload.io.descriptor.valid := rawPayloadDescriptorPendingReg
  rawPayload.io.descriptor.bits := rawDescriptorReg
  fixedPayload.io.descriptor.valid := fixedPayloadDescriptorPendingReg
  fixedPayload.io.descriptor.bits := mappedDescriptorReg
  huffmanPayload.io.descriptor.valid :=
    huffmanPayloadDescriptorPendingReg
  huffmanPayload.io.descriptor.bits := mappedDescriptorReg
  when(rawPayload.io.descriptor.fire) {
    rawPayloadDescriptorPendingReg := false.B
  }
  when(fixedPayload.io.descriptor.fire) {
    fixedPayloadDescriptorPendingReg := false.B
  }
  when(huffmanPayload.io.descriptor.fire) {
    huffmanPayloadDescriptorPendingReg := false.B
    replayDescriptorPendingReg := true.B
    artifactReusePendingReg := true.B
  }
  when(rawPayload.io.cfg.fire) {
    rawPayloadDescriptorPendingReg := true.B
  }
  when(fixedPayload.io.cfg.fire) {
    fixedPayloadDescriptorPendingReg := true.B
  }
  when(huffmanPayload.io.cfg.fire) {
    huffmanPayloadDescriptorPendingReg := true.B
  }

  characterizationFilePhaseReg.foreach { filePhase =>
    import PredictiveEscapeHuffmanCompressorAddressedPhase._
    when(io.cfg.fire || fileAssembler.io.header.fire) {
      filePhase := FileHeader.U
    }
    when(rawPayload.io.cfg.fire) {
      filePhase := RawPayload.U
    }
    when(fixedPayload.io.cfg.fire) {
      filePhase := FixedPayload.U
    }
    when(huffmanPayload.io.cfg.fire) {
      filePhase := HuffmanTree.U
    }
    when(artifacts.io.treeBytes.fire &&
        artifacts.io.treeBytes.bits.frameEnd) {
      filePhase := HuffmanEntropy.U
    }
    when(artifacts.io.entropyBytes.fire &&
        artifacts.io.entropyBytes.bits.frameEnd) {
      filePhase := Mux(
        decisionReg.sideCount === 0.U,
        OutputDrain.U,
        HuffmanSide.U
      )
    }
    when((rawPayload.io.out.fire && rawPayload.io.out.bits.frameEnd) ||
        (fixedPayload.io.out.fire && fixedPayload.io.out.bits.frameEnd) ||
        (huffmanPayload.io.out.fire && huffmanPayload.io.out.bits.frameEnd)) {
      filePhase := OutputDrain.U
    }
  }

  rawStore.io.denseRead <> rawPayload.io.denseRead
  rawPayload.io.denseIn <> rawStore.io.denseOut

  private val replayOwnsMappedDense = replayBuildPhase || replayEncodePhase
  private val fixedOwnsMappedDense = stateReg === sFile &&
    decisionReg.mode === PredictiveEscapeMode.fixed
  mappedStore.io.denseRead.valid := Mux(
    replayOwnsMappedDense,
    mappedReplay.io.denseRead.valid,
    Mux(fixedOwnsMappedDense, fixedPayload.io.denseRead.valid, false.B)
  )
  mappedStore.io.denseRead.bits := Mux(
    replayOwnsMappedDense,
    mappedReplay.io.denseRead.bits,
    fixedPayload.io.denseRead.bits
  )
  mappedReplay.io.denseRead.ready :=
    replayOwnsMappedDense && mappedStore.io.denseRead.ready
  fixedPayload.io.denseRead.ready :=
    fixedOwnsMappedDense && mappedStore.io.denseRead.ready
  mappedReplay.io.denseIn.valid :=
    replayOwnsMappedDense && mappedStore.io.denseOut.valid
  mappedReplay.io.denseIn.bits := mappedStore.io.denseOut.bits
  fixedPayload.io.denseIn.valid :=
    fixedOwnsMappedDense && mappedStore.io.denseOut.valid
  fixedPayload.io.denseIn.bits := mappedStore.io.denseOut.bits
  mappedStore.io.denseOut.ready := Mux(
    replayOwnsMappedDense,
    mappedReplay.io.denseIn.ready,
    Mux(fixedOwnsMappedDense, fixedPayload.io.denseIn.ready, false.B)
  )

  private val fixedOwnsMappedSide = fixedOwnsMappedDense
  private val huffmanOwnsMappedSide = stateReg === sFile &&
    decisionReg.mode === PredictiveEscapeMode.huffman
  mappedStore.io.sideRead.valid := Mux(
    fixedOwnsMappedSide,
    fixedPayload.io.sideRead.valid,
    Mux(huffmanOwnsMappedSide, huffmanPayload.io.sideRead.valid, false.B)
  )
  mappedStore.io.sideRead.bits := Mux(
    fixedOwnsMappedSide,
    fixedPayload.io.sideRead.bits,
    huffmanPayload.io.sideRead.bits
  )
  fixedPayload.io.sideRead.ready :=
    fixedOwnsMappedSide && mappedStore.io.sideRead.ready
  huffmanPayload.io.sideRead.ready :=
    huffmanOwnsMappedSide && mappedStore.io.sideRead.ready
  fixedPayload.io.sideIn.valid :=
    fixedOwnsMappedSide && mappedStore.io.sideOut.valid
  fixedPayload.io.sideIn.bits := mappedStore.io.sideOut.bits
  huffmanPayload.io.sideIn.valid :=
    huffmanOwnsMappedSide && mappedStore.io.sideOut.valid
  huffmanPayload.io.sideIn.bits := mappedStore.io.sideOut.bits
  mappedStore.io.sideOut.ready := Mux(
    fixedOwnsMappedSide,
    fixedPayload.io.sideIn.ready,
    Mux(huffmanOwnsMappedSide, huffmanPayload.io.sideIn.ready, false.B)
  )

  rawStore.io.release.valid := rawReleasePendingReg
  rawStore.io.release.bits := configReg.frame.frameId
  mappedStore.io.release.valid := mappedReleasePendingReg
  mappedStore.io.release.bits := configReg.frame.frameId
  artifacts.io.release.valid := artifactReleasePendingReg
  artifacts.io.release.bits := configReg.frame.frameId
  when(rawStore.io.release.fire) { rawReleasePendingReg := false.B }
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
  io.in.ready := stateReg === sInput && !sourceBeatValidReg

  io.out.valid := bytePacker.io.out.valid && activeReg
  io.out.bits := bytePacker.io.out.bits
  bytePacker.io.out.ready := io.out.ready && activeReg

  private def clearTransaction(): Unit = {
    sourceBeatValidReg := false.B
    rawBeatPendingReg := false.B
    mapperBeatPendingReg := false.B
    rawDescriptorHeldReg := false.B
    mappedDescriptorHeldReg := false.B
    decisionHeldReg := false.B
    rawConfigPendingReg := false.B
    mapperConfigPendingReg := false.B
    mappedConfigPendingReg := false.B
    headerConfigPendingReg := false.B
    artifactConfigPendingReg := false.B
    replayDescriptorPendingReg := false.B
    headerDecisionPendingReg := false.B
    artifactReusePendingReg := false.B
    rawPayloadDescriptorPendingReg := false.B
    fixedPayloadDescriptorPendingReg := false.B
    huffmanPayloadDescriptorPendingReg := false.B
    rawReleasePendingReg := false.B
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
      rawConfigPendingReg := true.B
      mapperConfigPendingReg := true.B
      mappedConfigPendingReg := true.B
      headerConfigPendingReg := true.B
      artifactConfigPendingReg := overlapArtifactHistogramWithMapping.B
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
      sourceBeatReg := io.in.bits
      sourceBeatValidReg := true.B
      rawBeatPendingReg := true.B
      mapperBeatPendingReg := true.B
      inputItemsReg := nextInputItems
    }
  }
  when(sourceBeatValidReg && sourceBeatComplete) {
    sourceBeatValidReg := false.B
    rawBeatPendingReg := false.B
    mapperBeatPendingReg := false.B
    when(sourceBeatReg.frameEnd) {
      stateReg := sWaitStores
    }
  }
  when(stateReg === sWaitStores && rawDescriptorHeldReg &&
      mappedDescriptorHeldReg) {
    if (!overlapArtifactHistogramWithMapping) {
      artifactConfigPendingReg := true.B
      replayDescriptorPendingReg := true.B
    }
    stateReg := sArtifacts
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      rawReleasePendingReg := true.B
      mappedReleasePendingReg := true.B
      artifactReleasePendingReg := true.B
      stateReg := sRelease
    }
  }

  private val releasesComplete =
    (!rawReleasePendingReg || rawStore.io.release.fire) &&
      (!mappedReleasePendingReg || mappedStore.io.release.fire) &&
      (!artifactReleasePendingReg || artifacts.io.release.fire)
  when(stateReg === sRelease && releasesComplete) {
    activeReg := false.B
    stateReg := sIdle
    decisionHeldReg := false.B
    rawDescriptorHeldReg := false.B
    mappedDescriptorHeldReg := false.B
    publishResult(StreamStatus.Success)
  }

  private val childErrors = Seq(
    rawStore.io.error,
    mapper.io.error,
    mappedStore.io.error,
    mappedReplay.io.error,
    artifacts.io.error,
    selector.io.error,
    headerBuilder.io.error,
    rawPayload.io.error,
    fixedPayload.io.error,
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

  characterizationPhase.foreach { phase =>
    import PredictiveEscapeHuffmanCompressorAddressedPhase._
    val artifactSeen = characterizationArtifactDescriptorSeenReg.get
    val filePhase = characterizationFilePhaseReg.get

    phase := Idle.U
    when(resultValidReg) {
      phase := Result.U
    }.elsewhen(activeReg) {
      switch(stateReg) {
        is(sConfigure) {
          phase := Configure.U
        }
        is(sInput) {
          phase := InputMappingAndStorage.U
        }
        is(sWaitStores) {
          phase := StoreFinalize.U
        }
        is(sArtifacts) {
          when(replayDescriptorPendingReg || mappedReplay.io.busy) {
            phase := ArtifactReplay.U
          }.elsewhen(!artifactSeen) {
            phase := ArtifactBuild.U
          }.otherwise {
            phase := EntropyAndSelection.U
          }
        }
        is(sHeader) {
          phase := HeaderBuild.U
        }
        is(sFile) {
          // Payload configuration is intentionally launched before the exact
          // 40-byte header drains. Attribute those visible header cycles to
          // the header rather than to the already-configured payload child.
          phase := Mux(outputBytesReg < 40.U, FileHeader.U, filePhase)
        }
        is(sRelease) {
          phase := Release.U
        }
      }
    }
  }
}

object EmitPredictiveEscapeHuffmanCompressorAddressedUInt16_4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressorAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      outBytes = 1,
      useExplicitBlockRam = true,
      mapperQuotientBitsPerCycle = 3,
      registerArtifactCodebookWrites = true,
      overlapArtifactHistogramWithMapping = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_compressor_addressed_uint16_4096"
    )
  )
}

/** Emits the production-depth PEH1 forward top with the qpc3 mapper candidate. */
object EmitPredictiveEscapeHuffmanCompressorAddressedQpc3UInt16_4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressorAddressed(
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
      "build/" +
        "predictive_escape_huffman_compressor_addressed_qpc3_uint16_4096"
    )
  )
}

/** Emits the qpc3 candidate that overlaps mapping with histogram ingestion. */
object EmitPredictiveEscapeHuffmanCompressorAddressedQpc3OverlapUInt16_4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressorAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      outBytes = 1,
      useExplicitBlockRam = true,
      mapperQuotientBitsPerCycle = 3,
      registerArtifactCodebookWrites = true,
      overlapArtifactHistogramWithMapping = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_compressor_addressed_" +
        "qpc3_overlap_uint16_4096"
    )
  )
}
