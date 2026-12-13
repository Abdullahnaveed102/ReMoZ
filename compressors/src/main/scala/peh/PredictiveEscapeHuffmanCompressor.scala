/*
 * ReMoZ | peh | PredictiveEscapeHuffmanCompressor
 *
 * - Inputs: cfg (PredictiveEscapeCodecConfig), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.coding.FixedWidthDenseSideFramePacker
import modularhwcomp.families.predictiveescapehuffman._
import modularhwcomp.formats.predictiveescapehuffman.{
  PredictiveEscapeFileAssembler,
  PredictiveEscapeFixedPayloadSerializer,
  PredictiveEscapeFixedPayloadSerializerScheduled,
  PredictiveEscapeHeaderBuilder,
  PredictiveEscapeHuffmanPayloadSerializer,
  PredictiveEscapeRawPayloadSerializer
}
import modularhwcomp.protocol._

/** Stable identifiers for the optional PEH1 compressor characterization view. */
object PredictiveEscapeHuffmanCompressorPhase {
  final val Idle = 0
  final val Configure = 1
  final val Input = 2
  final val FrameCapture = 3
  final val CandidateAnalysis = 4
  final val HeaderBuild = 5
  final val RawFile = 6
  final val FixedFile = 7
  final val HuffmanFile = 8
  final val Result = 9
  final val Count = 10
  final val Width = 4

  val Names: Vector[String] = Vector(
    "idle",
    "configure",
    "input",
    "frame_capture",
    "candidate_analysis",
    "header_build",
    "raw_file",
    "fixed_file",
    "huffman_file",
    "result"
  )
}

/**
  * First complete bounded PEH1 compressor correctness composition.
  *
  * Source samples are atomically offered to exact-raw retention and the
  * previous-reconstructed mapper. The mapped record is retained while fixed
  * and sparse-Huffman candidates are built once. Exact byte costs select raw,
  * fixed, or Huffman; the selected payload is then joined with the frozen
  * header by [[PredictiveEscapeFileAssembler]]. Whole records are deliberately
  * register-backed in this baseline. Production memory and arithmetic recipes
  * can change later without changing the file or reconstruction contracts.
  */
class PredictiveEscapeHuffmanCompressor(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 64,
    val maxCodeEntries: Int = 64,
    val maxCodeBits: Int = 63,
    val outBytes: Int = 1,
    val exposeCharacterization: Boolean = false,
    val useIterativeMapper: Boolean = false,
    val useAddressedPrefixEncoder: Boolean = false,
    val useAddressedEntropyAnalyzer: Boolean = false,
    val useExplicitEntropyFrameBlockRam: Boolean = false,
    val useAddressedHuffmanFrameReader: Boolean = false,
    val useExplicitHuffmanFrameBlockRam: Boolean = false,
    val moduleId: Int = 720,
    val useScheduledFixedPayload: Boolean = false,
    val useExplicitFixedPayloadBlockRam: Boolean = false,
    val trustInternalFormatBoundaries: Boolean = false,
    val useRegisteredChildErrorBoundary: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= math.max(1, maxCodeEntries - 1))
  require(maxCodeBits <= 127)
  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))
  require(!useExplicitHuffmanFrameBlockRam || useAddressedHuffmanFrameReader,
    "explicit Huffman frame block RAM requires the addressed reader")
  require(!useExplicitEntropyFrameBlockRam || useAddressedEntropyAnalyzer,
    "explicit analyzer frame block RAM requires the addressed analyzer")
  require(!useExplicitFixedPayloadBlockRam || useScheduledFixedPayload,
    "explicit fixed-payload block RAM requires the scheduled serializer")
  require(!useScheduledFixedPayload || maxFrameSamples >= 2,
    "the scheduled fixed-payload reader requires at least two frame slots")

  // Standalone/default format boundaries remain defensive. The opt-in
  // production specialization trusts only headers and section markers made by
  // children in this closed composition; frame identity, deep storage checks,
  // entropy-analysis identity, and every external input check remain active.

  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val MaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new PredictiveEscapeCodecConfig(maxFrameSamples, sampleBits)))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  // This opt-in view is absent from normal emitters and production RTL. It
  // exposes only the coarse controller phase, so it cannot alter PEH1 bytes,
  // stream ownership, storage contents, or candidate-selection semantics.
  val characterizationPhase = if (exposeCharacterization) {
    Some(IO(Output(UInt(PredictiveEscapeHuffmanCompressorPhase.Width.W))))
  } else {
    None
  }

  val resetChildrenReg = RegInit(false.B)
  resetChildrenReg := false.B
  val childReset = reset.asBool || resetChildrenReg

  val childErrorPendingReg =
    if (useRegisteredChildErrorBoundary) Some(RegInit(false.B)) else None
  val childErrorStatusReg =
    if (useRegisteredChildErrorBoundary)
      Some(RegInit(StreamStatus.InternalError)) else None
  private val rawWriter = withReset(childReset) {
    Module(new PredictiveEscapeRawFrameWriter(
      sampleBits, signedData, maxFrameSamples))
  }
  private val mapper: PredictiveEscapeMapperBase = withReset(childReset) {
    if (useIterativeMapper) {
      Module(new PredictiveEscapeMapperIterative(
        sampleBits, signedData, maxFrameSamples))
    } else {
      Module(new PredictiveEscapeMapper(
        sampleBits, signedData, maxFrameSamples))
    }
  }
  private val mappedWriter = withReset(childReset) {
    Module(new PredictiveEscapeFrameWriter(
      sampleBits, signedData, maxFrameSamples))
  }
  private val fixedPacker =
    if (useScheduledFixedPayload) None
    else Some(withReset(childReset) {
      Module(new FixedWidthDenseSideFramePacker(
        7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits))
    })
  private val analyzer: PredictiveEscapeEntropyAnalyzerBase =
      withReset(childReset) {
    if (useAddressedEntropyAnalyzer) {
      Module(new PredictiveEscapeEntropyAnalyzerAddressed(
        sampleBits,
        signedData,
        maxFrameSamples,
        maxCodeEntries,
        maxCodeBits,
        useExplicitBlockRam = useExplicitEntropyFrameBlockRam
      ))
    } else {
      Module(new PredictiveEscapeEntropyAnalyzer(
        sampleBits,
        signedData,
        maxFrameSamples,
        maxCodeEntries,
        maxCodeBits
      ))
    }
  }
  private val selector = withReset(childReset) {
    Module(new PredictiveEscapeCandidateSelector(
      sampleBits, maxFrameSamples, maxCodeEntries, maxCodeBits))
  }
  private val headerBuilder = withReset(childReset) {
    Module(new PredictiveEscapeHeaderBuilder(
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits
    ))
  }
  private val rawPayload = withReset(childReset) {
    Module(new PredictiveEscapeRawPayloadSerializer(
      sampleBits, signedData, maxFrameSamples,
      validateHeaderInput = !trustInternalFormatBoundaries))
  }
  private val fixedPayload =
    if (useScheduledFixedPayload) None
    else Some(withReset(childReset) {
      Module(new PredictiveEscapeFixedPayloadSerializer(
        sampleBits, signedData, maxFrameSamples,
        validateHeaderInput = !trustInternalFormatBoundaries))
    })
  private val scheduledFixedPayload =
    if (useScheduledFixedPayload) {
      Some(withReset(childReset) {
        Module(new PredictiveEscapeFixedPayloadSerializerScheduled(
          sampleBits,
          signedData,
          maxFrameSamples,
          useExplicitBlockRam = useExplicitFixedPayloadBlockRam,
          validateHeaderInput = !trustInternalFormatBoundaries
        ))
      })
    } else None
  private val huffmanPayload = withReset(childReset) {
    Module(new PredictiveEscapeHuffmanPayloadSerializer(
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits,
      useAddressedPrefixEncoder = useAddressedPrefixEncoder,
      // The only producer here is the validated deterministic artifact
      // builder. Standalone serializers retain checked loading by default.
      validateAddressedCodebook = false,
      // The tree and codebook are sibling outputs of that same validated
      // builder. Avoid rebuilding topology/uniqueness with a dynamic bitmap
      // after the candidate and header stages have preserved their identity.
      validateTreeInput = false,
      // Sequential addressed capture removes the payload wrapper's second
      // materialized mapped-frame copy. The reference serializer remains the
      // default for standalone and non-production compositions.
      useAddressedFrameReader = useAddressedHuffmanFrameReader,
      useExplicitFrameBlockRam = useExplicitHuffmanFrameBlockRam,
      validateHeaderInput = !trustInternalFormatBoundaries
    ))
  }
  private val fileAssembler = withReset(childReset) {
    Module(new PredictiveEscapeFileAssembler(
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits,
      validateHeaderInput = !trustInternalFormatBoundaries,
      validatePayloadMarkers = !trustInternalFormatBoundaries
    ))
  }
  private val bytePacker = withReset(childReset) {
    Module(new BytePacker(outBytes))
  }

  mappedWriter.io.in <> mapper.io.out
  selector.io.in <> analyzer.io.out
  rawPayload.io.cfg <> fileAssembler.io.rawConfig
  huffmanPayload.io.cfg <> fileAssembler.io.huffmanConfig
  fileAssembler.io.raw <> rawPayload.io.out
  fileAssembler.io.huffman <> huffmanPayload.io.out
  if (useScheduledFixedPayload) {
    val payload = scheduledFixedPayload.get
    payload.io.cfg <> fileAssembler.io.fixedConfig
    fileAssembler.io.fixed <> payload.io.out
  } else {
    val payload = fixedPayload.get
    payload.io.cfg <> fileAssembler.io.fixedConfig
    fileAssembler.io.fixed <> payload.io.out
  }
  val activeReg = RegInit(false.B)
  bytePacker.io.in <> fileAssembler.io.out
  if (useRegisteredChildErrorBoundary) {
    io.out.valid := bytePacker.io.out.valid && activeReg && !childErrorPendingReg.get
    io.out.bits := bytePacker.io.out.bits
    bytePacker.io.out.ready := io.out.ready && activeReg && !childErrorPendingReg.get
  } else {
    io.out <> bytePacker.io.out
  }

  val Seq(sIdle, sConfigure, sInput, sWaitFrames, sAnalyze, sHeader, sFile) =
    Enum(7)
  val stateReg = RegInit(sIdle)
  val configReg = Reg(new PredictiveEscapeCodecConfig(
    maxFrameSamples, sampleBits))
  val resultReg = Reg(new FrameResult(1))
  val resultValidReg = RegInit(false.B)

  val rawConfigPendingReg = RegInit(false.B)
  val mapperConfigPendingReg = RegInit(false.B)
  val mappedConfigPendingReg = RegInit(false.B)
  val headerConfigPendingReg = RegInit(false.B)

  val sourceBeatReg = Reg(new SampleBeat(1, sampleBits))
  val sourceBeatValidReg = RegInit(false.B)
  val rawBeatPendingReg = RegInit(false.B)
  val mappedBeatPendingReg = RegInit(false.B)
  val inputItemsReg = RegInit(0.U(64.W))
  val outputBytesReg = RegInit(0.U(64.W))

  val rawFrameReg = Reg(new DenseSideStoredFrame(
    sampleBits, 1, maxFrameSamples, 1, 16, MetadataBits))
  val mappedFrameReg = Reg(new DenseSideStoredFrame(
    7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits))
  val fixedFrameReg =
    if (useScheduledFixedPayload) None
    else Some(Reg(new FixedWidthDenseSideStoredFrame(
      7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits)))
  val selectedReg = Reg(new PredictiveEscapeSelectedCandidate(
    maxFrameSamples, maxCodeEntries, maxCodeBits))
  val rawFrameHeldReg = RegInit(false.B)
  val mappedFrameHeldReg = RegInit(false.B)
  val fixedFrameHeldReg =
    if (useScheduledFixedPayload) None
    else Some(RegInit(false.B))
  val selectedHeldReg = RegInit(false.B)

  val fixedLaunchPendingReg =
    if (useScheduledFixedPayload) None
    else Some(RegInit(false.B))
  val analysisLaunchPendingReg = RegInit(false.B)
  val selectedHeaderPendingReg = RegInit(false.B)
  val rawPayloadPendingReg = RegInit(false.B)
  val fixedPayloadPendingReg = RegInit(false.B)
  val huffmanFramePendingReg = RegInit(false.B)
  val huffmanAnalysisPendingReg = RegInit(false.B)

  val semanticConfig = Wire(new PredictiveEscapeConfig(
    maxFrameSamples, sampleBits))
  semanticConfig.frameId := configReg.frame.frameId
  semanticConfig.sampleCount :=
    configReg.frame.sourceItemCount(CountBits - 1, 0)
  semanticConfig.errorBound := configReg.errorBound
  semanticConfig.restartInterval := configReg.restartInterval

  rawWriter.io.config.valid := rawConfigPendingReg
  rawWriter.io.config.bits := semanticConfig
  mapper.io.config.valid := mapperConfigPendingReg
  mapper.io.config.bits := semanticConfig
  mappedWriter.io.config.valid := mappedConfigPendingReg
  mappedWriter.io.config.bits := semanticConfig
  headerBuilder.io.config.valid := headerConfigPendingReg
  headerBuilder.io.config.bits := semanticConfig

  when(rawWriter.io.config.fire) { rawConfigPendingReg := false.B }
  when(mapper.io.config.fire) { mapperConfigPendingReg := false.B }
  when(mappedWriter.io.config.fire) { mappedConfigPendingReg := false.B }
  when(headerBuilder.io.config.fire) { headerConfigPendingReg := false.B }

  val allConfigLaunchesComplete =
    (!rawConfigPendingReg || rawWriter.io.config.fire) &&
      (!mapperConfigPendingReg || mapper.io.config.fire) &&
      (!mappedConfigPendingReg || mappedWriter.io.config.fire) &&
      (!headerConfigPendingReg || headerBuilder.io.config.fire)

  io.cfg.ready := stateReg === sIdle && !activeReg && !resultValidReg &&
    !resetChildrenReg
  io.result.valid := (if (useRegisteredChildErrorBoundary)
    resultValidReg && !childErrorPendingReg.get
  else resultValidReg)
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  val configuredCount = configReg.frame.sourceItemCount
  val nextInputItems = inputItemsReg + 1.U
  val inputMalformed = stateReg === sInput && io.in.valid && (
    io.in.bits.nSamples =/= 1.U ||
      io.in.bits.frameStart =/= (inputItemsReg === 0.U) ||
      nextInputItems > configuredCount ||
      io.in.bits.frameEnd =/= (nextInputItems === configuredCount))
  io.in.ready := stateReg === sInput && !sourceBeatValidReg

  rawWriter.io.in.valid := sourceBeatValidReg && rawBeatPendingReg
  rawWriter.io.in.bits := sourceBeatReg
  mapper.io.in.valid := sourceBeatValidReg && mappedBeatPendingReg
  mapper.io.in.bits := sourceBeatReg
  val rawBeatComplete = !rawBeatPendingReg || rawWriter.io.in.fire
  val mappedBeatComplete = !mappedBeatPendingReg || mapper.io.in.fire
  when(rawWriter.io.in.fire) {
    rawBeatPendingReg := false.B
  }
  when(mapper.io.in.fire) {
    mappedBeatPendingReg := false.B
  }

  rawWriter.io.out.ready := activeReg && !rawFrameHeldReg
  mappedWriter.io.out.ready := activeReg && !mappedFrameHeldReg
  when(rawWriter.io.out.fire) {
    rawFrameReg := rawWriter.io.out.bits
    rawFrameHeldReg := true.B
  }
  when(mappedWriter.io.out.fire) {
    mappedFrameReg := mappedWriter.io.out.bits
    mappedFrameHeldReg := true.B
  }

  analyzer.io.in.valid :=
    stateReg === sAnalyze && analysisLaunchPendingReg
  analyzer.io.in.bits := mappedFrameReg
  when(analyzer.io.in.fire) { analysisLaunchPendingReg := false.B }

  fixedPacker.foreach { packer =>
    val launchPending = fixedLaunchPendingReg.get
    val frameHeld = fixedFrameHeldReg.get
    packer.io.in.valid :=
      stateReg === sAnalyze && launchPending
    packer.io.in.bits := mappedFrameReg
    when(packer.io.in.fire) { launchPending := false.B }
    packer.io.out.ready := stateReg === sAnalyze && !frameHeld
    when(packer.io.out.fire) {
      fixedFrameReg.get := packer.io.out.bits
      frameHeld := true.B
    }
  }

  selector.io.out.ready := stateReg === sAnalyze && !selectedHeldReg
  when(selector.io.out.fire) {
    selectedReg := selector.io.out.bits
    selectedHeldReg := true.B
  }

  headerBuilder.io.selected.valid :=
    stateReg === sHeader && selectedHeaderPendingReg
  headerBuilder.io.selected.bits := selectedReg
  when(headerBuilder.io.selected.fire) {
    selectedHeaderPendingReg := false.B
  }
  fileAssembler.io.header.valid :=
    stateReg === sHeader && headerBuilder.io.out.valid
  fileAssembler.io.header.bits := headerBuilder.io.out.bits
  headerBuilder.io.out.ready :=
    stateReg === sHeader && fileAssembler.io.header.ready

  rawPayload.io.in.valid :=
    stateReg === sFile && rawPayloadPendingReg
  rawPayload.io.in.bits := rawFrameReg
  fixedPayload.foreach { payload =>
    payload.io.in.valid :=
      stateReg === sFile && fixedPayloadPendingReg
    payload.io.in.bits := fixedFrameReg.get
    when(payload.io.in.fire) { fixedPayloadPendingReg := false.B }
  }
  scheduledFixedPayload.foreach { payload =>
    payload.io.in.valid :=
      stateReg === sFile && fixedPayloadPendingReg
    payload.io.in.bits := mappedFrameReg
    when(payload.io.in.fire) { fixedPayloadPendingReg := false.B }
  }
  huffmanPayload.io.frame.valid :=
    stateReg === sFile && huffmanFramePendingReg
  huffmanPayload.io.frame.bits := mappedFrameReg
  huffmanPayload.io.analysis.valid :=
    stateReg === sFile && huffmanAnalysisPendingReg
  huffmanPayload.io.analysis.bits := selectedReg.analysis
  when(rawPayload.io.in.fire) { rawPayloadPendingReg := false.B }
  when(huffmanPayload.io.frame.fire) { huffmanFramePendingReg := false.B }
  when(huffmanPayload.io.analysis.fire) {
    huffmanAnalysisPendingReg := false.B
  }

  def clearTransaction(): Unit = {
    sourceBeatValidReg := false.B
    rawBeatPendingReg := false.B
    mappedBeatPendingReg := false.B
    rawFrameHeldReg := false.B
    mappedFrameHeldReg := false.B
    fixedFrameHeldReg.foreach(_ := false.B)
    selectedHeldReg := false.B
    fixedLaunchPendingReg.foreach(_ := false.B)
    analysisLaunchPendingReg := false.B
    selectedHeaderPendingReg := false.B
    rawPayloadPendingReg := false.B
    fixedPayloadPendingReg := false.B
    huffmanFramePendingReg := false.B
    huffmanAnalysisPendingReg := false.B
    childErrorPendingReg.foreach(_ := false.B)
  }

  def terminate(status: StreamStatus.Type): Unit = {
    activeReg := false.B
    stateReg := sIdle
    resetChildrenReg := true.B
    clearTransaction()
    rawConfigPendingReg := false.B
    mapperConfigPendingReg := false.B
    mappedConfigPendingReg := false.B
    headerConfigPendingReg := false.B
    resultReg.frameId := configReg.frame.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItemsReg
    resultReg.outputItems(0) := outputBytesReg
    resultReg.outputBytes(0) := outputBytesReg
    resultReg.blockCount := 0.U
    resultValidReg := true.B
  }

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
      mappedBeatPendingReg := true.B
      inputItemsReg := nextInputItems
    }
  }

  when(sourceBeatValidReg && rawBeatComplete && mappedBeatComplete) {
    sourceBeatValidReg := false.B
    rawBeatPendingReg := false.B
    mappedBeatPendingReg := false.B
    when(sourceBeatReg.frameEnd) {
      stateReg := sWaitFrames
    }
  }

  when(stateReg === sWaitFrames && rawFrameHeldReg && mappedFrameHeldReg) {
    fixedLaunchPendingReg.foreach(_ := true.B)
    analysisLaunchPendingReg := true.B
    stateReg := sAnalyze
  }

  val fixedCandidateReady =
    if (useScheduledFixedPayload) true.B else fixedFrameHeldReg.get
  when(stateReg === sAnalyze && fixedCandidateReady && selectedHeldReg) {
    selectedHeaderPendingReg := true.B
    stateReg := sHeader
  }

  when(fileAssembler.io.header.fire) {
    rawPayloadPendingReg :=
      selectedReg.decision.mode === PredictiveEscapeMode.raw
    fixedPayloadPendingReg :=
      selectedReg.decision.mode === PredictiveEscapeMode.fixed
    huffmanFramePendingReg :=
      selectedReg.decision.mode === PredictiveEscapeMode.huffman
    huffmanAnalysisPendingReg :=
      selectedReg.decision.mode === PredictiveEscapeMode.huffman
    stateReg := sFile
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      activeReg := false.B
      stateReg := sIdle
      clearTransaction()
      resultReg.frameId := configReg.frame.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputItemsReg
      resultReg.outputItems(0) := nextBytes
      resultReg.outputBytes(0) := nextBytes
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  val childErrors =
    Seq(
      rawWriter.io.error,
      mapper.io.error,
      mappedWriter.io.error
    ) ++
      fixedPacker.toSeq.map(_.io.error) ++
      Seq(
        analyzer.io.error,
        selector.io.error,
        headerBuilder.io.error,
        rawPayload.io.error
      ) ++
      fixedPayload.toSeq.map(_.io.error) ++
      scheduledFixedPayload.toSeq.map(_.io.error) ++
      Seq(
        huffmanPayload.io.error,
        fileAssembler.io.error
      )
  val childError = childErrors.map(_.valid).reduce(_ || _)
  val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits)
  )
  if (useRegisteredChildErrorBoundary) {
    // Capture after ordinary success logic. A coincident final-byte error
    // hides the provisional success for one cycle and then overwrites it.
    when(activeReg && childError) {
      childErrorPendingReg.get := true.B
      childErrorStatusReg.get := childErrorStatus
    }
    when(childErrorPendingReg.get) {
      terminate(childErrorStatusReg.get)
      childErrorPendingReg.get := false.B
    }
  } else {
    when(activeReg && childError) {
      terminate(childErrorStatus)
    }
  }

  characterizationPhase.foreach { phase =>
    import PredictiveEscapeHuffmanCompressorPhase._

    phase := Idle.U
    when(resultValidReg) {
      phase := Result.U
    }.elsewhen(activeReg) {
      switch(stateReg) {
        is(sConfigure) { phase := Configure.U }
        is(sInput) { phase := Input.U }
        is(sWaitFrames) { phase := FrameCapture.U }
        is(sAnalyze) { phase := CandidateAnalysis.U }
        is(sHeader) { phase := HeaderBuild.U }
        is(sFile) {
          phase := MuxLookup(
            selectedReg.decision.mode,
            RawFile.U,
            Seq(
              PredictiveEscapeMode.raw -> RawFile.U,
              PredictiveEscapeMode.fixed -> FixedFile.U,
              PredictiveEscapeMode.huffman -> HuffmanFile.U
            )
          )
        }
      }
    }
  }
}

object EmitPredictiveEscapeHuffmanCompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      outBytes = 1
    ),
    Array("--target-dir", "build/predictive_escape_huffman_compressor_u16")
  )
}

/** Emits the complete 64-sample UInt16 correctness baseline for OOC routing. */
object EmitPredictiveEscapeHuffmanCompressorUInt16Baseline64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      outBytes = 1
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_compressor_uint16_baseline_64"
    )
  )
}

/** Emits the complete 64-sample candidate with the exact iterative mapper. */
object EmitPredictiveEscapeHuffmanCompressorUInt16IterativeMapper64
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      outBytes = 1,
      useIterativeMapper = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_compressor_uint16_iterative_mapper_64"
    )
  )
}

/**
  * Emits the first PEH1 production candidate with qualified mapper arithmetic
  * and a narrow symbol-addressed Huffman prefix lookup.
  */
object EmitPredictiveEscapeHuffmanCompressorUInt16Addressed64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_compressor_uint16_addressed_64"
    )
  )
}

/**
  * Emits the next PEH1 record-transport candidate: addressed analysis and
  * addressed Huffman replay around the already-qualified arithmetic/coding.
  */
object EmitPredictiveEscapeHuffmanCompressorUInt16AddressedAnalyzer64
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true,
      useAddressedEntropyAnalyzer = true,
      useExplicitEntropyFrameBlockRam = true,
      useAddressedHuffmanFrameReader = true,
      useExplicitHuffmanFrameBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_compressor_uint16_addressed_analyzer_64"
    )
  )
}

/**
  * Emits the fully addressed candidate with scheduled fixed-payload storage.
  * The baseline packer, retained fixed-width record, and baseline serializer
  * are absent from this elaboration rather than merely disabled at runtime.
  */
object EmitPredictiveEscapeHuffmanCompressorUInt16ScheduledFixed64
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true,
      useAddressedEntropyAnalyzer = true,
      useExplicitEntropyFrameBlockRam = true,
      useAddressedHuffmanFrameReader = true,
      useExplicitHuffmanFrameBlockRam = true,
      useScheduledFixedPayload = true,
      useExplicitFixedPayloadBlockRam = true,
      trustInternalFormatBoundaries = true,
      useRegisteredChildErrorBoundary = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_compressor_uint16_scheduled_fixed_64"
    )
  )
}

/**
  * Isolates addressed entropy analysis from the optional late Huffman replay
  * adapter. This is the selection candidate when the analyzer storage cut is
  * useful but paying a second full-frame capture in the payload path is not.
  */
object EmitPredictiveEscapeHuffmanCompressorUInt16AddressedAnalyzerOnly64
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true,
      useAddressedEntropyAnalyzer = true,
      useExplicitEntropyFrameBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_compressor_uint16_addressed_analyzer_only_64"
    )
  )
}

/**
  * Emits the first production-depth UInt16 PEH1 forward checkpoint.
  *
  * This keeps the selected bounded architecture and byte semantics unchanged
  * while scaling retained sample capacity to 4,096 and the seven-bit Huffman
  * alphabet to its complete 128-symbol domain.
  */
object EmitPredictiveEscapeHuffmanCompressorUInt16ScheduledFixed4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true,
      useAddressedEntropyAnalyzer = true,
      useExplicitEntropyFrameBlockRam = true,
      useAddressedHuffmanFrameReader = true,
      useExplicitHuffmanFrameBlockRam = true,
      useScheduledFixedPayload = true,
      useExplicitFixedPayloadBlockRam = true,
      trustInternalFormatBoundaries = true,
      useRegisteredChildErrorBoundary = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_compressor_uint16_scheduled_fixed_4096"
    )
  )
}
