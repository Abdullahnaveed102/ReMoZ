/*
 * ReMoZ | boh | BlockOffsetHuffmanCompressor
 *
 * Encode offsets from each block minimum with one Huffman tree per frame.
 * - Inputs: cfg sets the frame parameters; in carries integer samples.
 * - Outputs: out carries BOH1 bytes; result reports frame status.
 * - Use the raw representation unless the coded frame is smaller.
 */

package modularhwcomp.pipelines.blockoffsethuffman

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  BytePacker,
  ScalarSampleLittleEndianSerializer
}
import modularhwcomp.blocking.{BlockCollector, BlockScheduler}
import modularhwcomp.coding.{
  BlockOffsetEncoder,
  BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated,
  BoundedSparseSymbolHistogram,
  BoundedSparseSymbolHistogramGrouped,
  BoundedSparseSymbolHistogramIterative,
  BoundedSparseSymbolHistogramPipelined,
  HuffmanPrefixEncoder,
  MsbEntropyBitToByte,
  SparseHuffmanEntropyBitCount
}
import modularhwcomp.formats.blockoffsethuffman.{
  BlockOffsetHuffmanHeader,
  BlockOffsetHuffmanHeaderSerializer,
  BlockOffsetHuffmanTreeSerializer
}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._
import modularhwcomp.statistics.{BitWidthDetector, SequentialBlockMinMax}

/** Stable identifiers for the optional BOH compressor characterization view. */
object BlockOffsetHuffmanCompressorPhase {
  final val Idle = 0
  final val FirstPass = 1
  final val HistogramFinalize = 2
  final val ArtifactBuild = 3
  final val EntropySizing = 4
  final val Decision = 5
  final val Header = 6
  final val RawReplay = 7
  final val BaseReplay = 8
  final val TreeEmit = 9
  final val EntropyReplay = 10
  final val OutputDrain = 11
  final val Result = 12
  final val Count = 13
  final val Width = 4

  val Names: Vector[String] = Vector(
    "idle",
    "first_pass",
    "histogram_finalize",
    "artifact_build",
    "entropy_sizing",
    "decision",
    "header",
    "raw_replay",
    "base_replay",
    "tree_emit",
    "entropy_replay",
    "output_drain",
    "result"
  )
}

/**
  * Complete bounded BOH1 compressor with exact raw fallback.
  *
  * The first pass converts independently scheduled blocks to minimum-relative
  * offsets while the retention controller stores raw samples, bases, and
  * offsets in explicit memories. A sparse histogram and deterministic Huffman
  * builder produce one frame codebook; the reusable weighted-length stage
  * computes the exact entropy size before the retention controller applies the
  * strict-smaller decision.
  *
  * Compressed output order is fixed as header, little-endian block bases,
  * compact preorder tree, and MSB-first entropy bytes. Raw output is the same
  * header followed by exact little-endian source samples. Family artifacts are
  * held until their selected section, so all interfaces remain stallable.
  */
class BlockOffsetHuffmanCompressor(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val maxBlockSize: Int = 64,
    val maxLeaves: Int = 128,
    val maxCodeBits: Int = 32,
    val outBytes: Int = 4,
    val signedData: Boolean = false,
    val useExplicitBlockRam: Boolean = true,
    val useIterativeHistogram: Boolean = true,
    val usePipelinedHistogram: Boolean = true,
    val useParentTableConverter: Boolean = true,
    val exposeCharacterization: Boolean = false,
    val moduleId: Int = 640,
    val useGroupedHistogram: Boolean = false,
    val histogramGroupSize: Int = 8
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxBlockSize >= 1 && maxBlockSize <= 64)
  require(maxLeaves >= 1 && maxLeaves <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 32)
  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val maxEntropyBits = maxFrameSamples * maxCodeBits
  private val headerBytes = 28

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new BlockOffsetHuffmanCodecConfig(maxBlockSize)))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  // This opt-in output is absent from every production emitter. It exposes a
  // coarse semantic phase only to the cycle-characterization elaboration, so
  // measurement cannot change BOH1 bytes, handshakes, or routed production IO.
  val characterizationPhase = if (exposeCharacterization) {
    Some(IO(Output(UInt(BlockOffsetHuffmanCompressorPhase.Width.W))))
  } else {
    None
  }

  val cleanupResetReg = RegInit(false.B)
  cleanupResetReg := false.B
  val childReset = reset.asBool || cleanupResetReg

  private val scheduler = withReset(childReset) {
    Module(new BlockScheduler(sampleBits, maxBlockSize))
  }
  private val collector = withReset(childReset) {
    Module(new BlockCollector(sampleBits, maxBlockSize))
  }
  private val minMax = withReset(childReset) {
    Module(new SequentialBlockMinMax(
      sampleBits, maxBlockSize, signedData))
  }
  private val bitWidth = withReset(childReset) {
    Module(new BitWidthDetector(sampleBits, maxBlockSize))
  }
  private val offsetEncoder = withReset(childReset) {
    Module(new BlockOffsetEncoder(sampleBits, maxBlockSize))
  }
  private val retention = withReset(childReset) {
    Module(new BlockOffsetHuffmanRetentionController(
      sampleBits,
      maxFrameSamples,
      maxBlockSize,
      maxLeaves,
      maxCodeBits,
      useExplicitBlockRam
    ))
  }
  // Common wires keep every timing-selected histogram behind the same exact
  // sorted sparse-record contract. Architectures differ only in reservation
  // schedule and physical lookup width; BOH bytes and fallback remain fixed.
  private val histogramCfgValid = Wire(Bool())
  private val histogramCfgReady = Wire(Bool())
  private val histogramCfgBits = Wire(new SparseSymbolHistogramConfig(
    sampleBits, maxFrameSamples, maxLeaves))
  private val histogramInValid = Wire(Bool())
  private val histogramInReady = Wire(Bool())
  private val histogramInBits = Wire(new EntropySymbolBeat(sampleBits))
  private val histogramOutValid = Wire(Bool())
  private val histogramOutReady = Wire(Bool())
  private val histogramOutBits = Wire(new SparseSymbolHistogramRecord(
    sampleBits, maxFrameSamples, maxLeaves))
  private val histogramError = Wire(Valid(StreamStatus()))

  if (useGroupedHistogram) {
    val histogram = withReset(childReset) {
      Module(new BoundedSparseSymbolHistogramGrouped(
        sampleBits, maxFrameSamples, maxLeaves, histogramGroupSize))
    }
    histogram.io.cfg.valid := histogramCfgValid
    histogram.io.cfg.bits := histogramCfgBits
    histogramCfgReady := histogram.io.cfg.ready
    histogram.io.in.valid := histogramInValid
    histogram.io.in.bits := histogramInBits
    histogramInReady := histogram.io.in.ready
    histogramOutValid := histogram.io.out.valid
    histogramOutBits := histogram.io.out.bits
    histogram.io.out.ready := histogramOutReady
    histogramError := histogram.io.error
  } else if (useIterativeHistogram) {
    val histogram = withReset(childReset) {
      Module(new BoundedSparseSymbolHistogramIterative(
        sampleBits, maxFrameSamples, maxLeaves))
    }
    histogram.io.cfg.valid := histogramCfgValid
    histogram.io.cfg.bits := histogramCfgBits
    histogramCfgReady := histogram.io.cfg.ready
    histogram.io.in.valid := histogramInValid
    histogram.io.in.bits := histogramInBits
    histogramInReady := histogram.io.in.ready
    histogramOutValid := histogram.io.out.valid
    histogramOutBits := histogram.io.out.bits
    histogram.io.out.ready := histogramOutReady
    histogramError := histogram.io.error
  } else if (usePipelinedHistogram) {
    val histogram = withReset(childReset) {
      Module(new BoundedSparseSymbolHistogramPipelined(
        sampleBits, maxFrameSamples, maxLeaves))
    }
    histogram.io.cfg.valid := histogramCfgValid
    histogram.io.cfg.bits := histogramCfgBits
    histogramCfgReady := histogram.io.cfg.ready
    histogram.io.in.valid := histogramInValid
    histogram.io.in.bits := histogramInBits
    histogramInReady := histogram.io.in.ready
    histogramOutValid := histogram.io.out.valid
    histogramOutBits := histogram.io.out.bits
    histogram.io.out.ready := histogramOutReady
    histogramError := histogram.io.error
  } else {
    val histogram = withReset(childReset) {
      Module(new BoundedSparseSymbolHistogram(
        sampleBits, maxFrameSamples, maxLeaves))
    }
    histogram.io.cfg.valid := histogramCfgValid
    histogram.io.cfg.bits := histogramCfgBits
    histogramCfgReady := histogram.io.cfg.ready
    histogram.io.in.valid := histogramInValid
    histogram.io.in.bits := histogramInBits
    histogramInReady := histogram.io.in.ready
    histogramOutValid := histogram.io.out.valid
    histogramOutBits := histogram.io.out.bits
    histogram.io.out.ready := histogramOutReady
    histogramError := histogram.io.error
  }
  private val artifactBuilder = withReset(childReset) {
    Module(new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      sampleBits,
      maxFrameSamples,
      maxLeaves,
      maxCodeBits,
      useParentTableConverter = useParentTableConverter
    ))
  }
  private val entropyBitCount = withReset(childReset) {
    Module(new SparseHuffmanEntropyBitCount(
      sampleBits, maxFrameSamples, maxLeaves, maxCodeBits))
  }
  private val header = withReset(childReset) {
    Module(new BlockOffsetHuffmanHeaderSerializer(
      maxFrameSamples,
      maxBlockSize,
      maxLeaves,
      maxCodeBits,
      validateInput = false
    ))
  }
  private val tree = withReset(childReset) {
    Module(new BlockOffsetHuffmanTreeSerializer(
      sampleBits,
      maxFrameSamples,
      maxLeaves,
      validateLeafUniqueness = false,
      validateInput = false
    ))
  }
  private val prefix = withReset(childReset) {
    Module(new HuffmanPrefixEncoder(
      sampleBits,
      maxFrameSamples,
      maxLeaves,
      maxCodeBits,
      validateCodebook = false
    ))
  }
  private val entropySymbolStage = withReset(childReset) {
    Module(new ElasticBuffer(
      new EntropySymbolBeat(sampleBits),
      entries = 2,
      isolateReady = true
    ))
  }
  private val entropyBytes = withReset(childReset) {
    Module(new MsbEntropyBitToByte(maxEntropyBits))
  }
  private val rawBytes = withReset(childReset) {
    Module(new ScalarSampleLittleEndianSerializer(sampleBits))
  }
  private val baseBytes = withReset(childReset) {
    Module(new ScalarSampleLittleEndianSerializer(sampleBits))
  }
  private val bytePacker = withReset(childReset) {
    Module(new BytePacker(outBytes))
  }

  collector.io.in <> scheduler.io.out
  minMax.io.in <> collector.io.out
  bitWidth.io.in <> minMax.io.out
  offsetEncoder.io.in <> bitWidth.io.out
  retention.io.in <> offsetEncoder.io.out
  prefix.io.in <> entropySymbolStage.io.out
  entropyBytes.io.in <> prefix.io.out
  io.out <> bytePacker.io.out

  private val states = Enum(7)
  private val sIdle = states(0)
  private val sWaitDecision = states(1)
  private val sHeader = states(2)
  private val sRaw = states(3)
  private val sBases = states(4)
  private val sTree = states(5)
  private val sEntropy = states(6)
  private val stateReg = RegInit(sIdle)

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg =
    Reg(new BlockOffsetHuffmanCodecConfig(maxBlockSize))
  val decisionReg = Reg(new BlockOffsetHuffmanHeader)
  val histogramReg = Reg(new SparseSymbolHistogramRecord(
    sampleBits, maxFrameSamples, maxLeaves))
  val treeReg = Reg(new HuffmanTreeRecord(
    sampleBits, maxFrameSamples, maxLeaves))
  val codebookReg = Reg(new HuffmanCodebook(
    sampleBits, maxFrameSamples, maxLeaves, maxCodeBits))
  val candidateReg = Reg(new BlockOffsetHuffmanCandidate(
    maxFrameSamples, maxLeaves, maxCodeBits))
  val resultReg = Reg(new FrameResult(1))

  val schedulerCfgPendingReg = RegInit(false.B)
  val retentionCfgPendingReg = RegInit(false.B)
  val histogramCfgPendingReg = RegInit(false.B)
  val counterHistogramPendingReg = RegInit(false.B)
  val counterCodebookPendingReg = RegInit(false.B)
  val candidatePendingReg = RegInit(false.B)
  val candidateIssuedReg = RegInit(false.B)
  val headerPendingReg = RegInit(false.B)
  val treePendingReg = RegInit(false.B)
  val prefixCodebookPendingReg = RegInit(false.B)
  val entropyCfgPendingReg = RegInit(false.B)
  val treeCapturedReg = RegInit(false.B)
  val codebookCapturedReg = RegInit(false.B)
  val firstPassDoneReg = RegInit(false.B)
  val analysisFailedReg = RegInit(false.B)
  private val characterizationHistogramCompleteReg =
    if (exposeCharacterization) Some(RegInit(false.B)) else None
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputItemsReg = RegInit(0.U(64.W))
  val outputBytesReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))

  io.cfg.ready :=
    stateReg === sIdle && !activeReg && !resultValidReg &&
      !cleanupResetReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  scheduler.io.cfg.valid := schedulerCfgPendingReg
  scheduler.io.cfg.bits.frameId := configReg.frame.frameId
  scheduler.io.cfg.bits.blockSize := configReg.blockSize
  when(scheduler.io.cfg.fire) {
    schedulerCfgPendingReg := false.B
  }

  retention.io.cfg.valid := retentionCfgPendingReg
  retention.io.cfg.bits := configReg
  when(retention.io.cfg.fire) {
    retentionCfgPendingReg := false.B
  }

  histogramCfgValid := histogramCfgPendingReg
  histogramCfgBits.frameId := configReg.frame.frameId
  histogramCfgBits.symbolCount :=
    configReg.frame.sourceItemCount
  when(histogramCfgValid && histogramCfgReady) {
    histogramCfgPendingReg := false.B
  }

  val inputEnabled =
    activeReg && expectedItemsReg =/= 0.U &&
      !schedulerCfgPendingReg && !retentionCfgPendingReg &&
      !histogramCfgPendingReg
  scheduler.io.in.valid := inputEnabled && io.in.valid
  scheduler.io.in.bits := io.in.bits
  io.in.ready := inputEnabled && scheduler.io.in.ready

  val analyzeFirstPass = !analysisFailedReg
  histogramInValid :=
    retention.io.firstPass.valid && analyzeFirstPass
  histogramInBits := retention.io.firstPass.bits
  retention.io.firstPass.ready := Mux(
    analyzeFirstPass, histogramInReady, true.B)

  when(retention.io.firstPass.fire &&
      retention.io.firstPass.bits.frameEnd) {
    firstPassDoneReg := true.B
  }

  artifactBuilder.io.in.valid :=
    histogramOutValid && !analysisFailedReg
  artifactBuilder.io.in.bits := histogramOutBits
  histogramOutReady :=
    artifactBuilder.io.in.ready && !analysisFailedReg
  val histogramOutFire = histogramOutValid && histogramOutReady
  when(histogramOutFire) {
    histogramReg := histogramOutBits
    counterHistogramPendingReg := true.B
  }
  characterizationHistogramCompleteReg.foreach { captured =>
    when(histogramOutFire) {
      captured := true.B
    }
  }

  artifactBuilder.io.tree.ready :=
    !treeCapturedReg && !analysisFailedReg
  when(artifactBuilder.io.tree.fire) {
    treeReg := artifactBuilder.io.tree.bits
    treeCapturedReg := true.B
  }

  artifactBuilder.io.codebook.ready :=
    !codebookCapturedReg && !analysisFailedReg
  when(artifactBuilder.io.codebook.fire) {
    codebookReg := artifactBuilder.io.codebook.bits
    codebookCapturedReg := true.B
    counterCodebookPendingReg := true.B
  }

  entropyBitCount.io.histogram.valid :=
    counterHistogramPendingReg && !analysisFailedReg
  entropyBitCount.io.histogram.bits := histogramReg
  when(entropyBitCount.io.histogram.fire) {
    counterHistogramPendingReg := false.B
  }

  entropyBitCount.io.codebook.valid :=
    counterCodebookPendingReg && !analysisFailedReg
  entropyBitCount.io.codebook.bits := codebookReg
  when(entropyBitCount.io.codebook.fire) {
    counterCodebookPendingReg := false.B
  }

  entropyBitCount.io.out.ready :=
    activeReg && !candidatePendingReg &&
      !candidateIssuedReg && !analysisFailedReg
  when(entropyBitCount.io.out.fire) {
    candidateReg.frameId := entropyBitCount.io.out.bits.frameId
    candidateReg.bounded := true.B
    candidateReg.leafCount :=
      entropyBitCount.io.out.bits.entryCount
    candidateReg.entropyBitCount :=
      entropyBitCount.io.out.bits.bitCount
    candidatePendingReg := true.B
  }

  val analysisError =
    histogramError.valid ||
      artifactBuilder.io.error.valid ||
      entropyBitCount.io.error.valid
  when(activeReg && analysisError) {
    analysisFailedReg := true.B
  }

  when(activeReg && expectedItemsReg =/= 0.U &&
      analysisFailedReg && firstPassDoneReg &&
      !candidatePendingReg && !candidateIssuedReg) {
    candidateReg.frameId := configReg.frame.frameId
    candidateReg.bounded := false.B
    candidateReg.leafCount := 0.U
    candidateReg.entropyBitCount := 0.U
    candidatePendingReg := true.B
  }

  retention.io.candidate.valid := candidatePendingReg
  retention.io.candidate.bits := candidateReg
  when(retention.io.candidate.fire) {
    candidatePendingReg := false.B
    candidateIssuedReg := true.B
  }

  retention.io.decision.ready :=
    activeReg && stateReg === sWaitDecision &&
      !headerPendingReg
  when(retention.io.decision.fire) {
    decisionReg := retention.io.decision.bits
    headerPendingReg := true.B
    stateReg := sHeader
    when(!retention.io.decision.bits.raw) {
      assert(treeCapturedReg && codebookCapturedReg,
        "BOH1 compressor: compressed decision lacks tree/codebook")
      treePendingReg := true.B
      prefixCodebookPendingReg := true.B
      entropyCfgPendingReg := true.B
    }
  }

  header.io.in.valid := headerPendingReg
  header.io.in.bits := decisionReg
  when(header.io.in.fire) {
    headerPendingReg := false.B
  }

  tree.io.in.valid := treePendingReg
  tree.io.in.bits := treeReg
  when(tree.io.in.fire) {
    treePendingReg := false.B
  }

  prefix.io.codebook.valid := prefixCodebookPendingReg
  prefix.io.codebook.bits := codebookReg
  when(prefix.io.codebook.fire) {
    prefixCodebookPendingReg := false.B
  }

  entropyBytes.io.cfg.valid := entropyCfgPendingReg
  entropyBytes.io.cfg.bits.frameId := configReg.frame.frameId
  entropyBytes.io.cfg.bits.bitCount :=
    decisionReg.entropyBitCount
  when(entropyBytes.io.cfg.fire) {
    entropyCfgPendingReg := false.B
  }
  entropyBytes.io.info.ready := true.B
  when(entropyBytes.io.info.fire) {
    assert(entropyBytes.io.info.bits.frameId ===
      configReg.frame.frameId,
      "BOH1 compressor: entropy frame identity changed")
    assert(entropyBytes.io.info.bits.bitCount ===
      decisionReg.entropyBitCount,
      "BOH1 compressor: entropy bit count changed during replay")
  }

  rawBytes.io.in.valid :=
    stateReg === sRaw && retention.io.rawOut.valid
  rawBytes.io.in.bits := retention.io.rawOut.bits
  retention.io.rawOut.ready :=
    stateReg === sRaw && rawBytes.io.in.ready

  baseBytes.io.in.valid :=
    stateReg === sBases && retention.io.baseOut.valid
  baseBytes.io.in.bits := retention.io.baseOut.bits
  retention.io.baseOut.ready :=
    stateReg === sBases && baseBytes.io.in.ready

  entropySymbolStage.io.in.valid :=
    stateReg === sEntropy && retention.io.offsetOut.valid
  entropySymbolStage.io.in.bits := retention.io.offsetOut.bits
  retention.io.offsetOut.ready :=
    stateReg === sEntropy && entropySymbolStage.io.in.ready

  val scalarByte = Wire(Decoupled(new ByteBeat(1)))
  scalarByte.valid := false.B
  scalarByte.bits.data := 0.U
  scalarByte.bits.nBytes := 1.U
  scalarByte.bits.frameStart := false.B
  scalarByte.bits.frameEnd := false.B

  header.io.out.ready := false.B
  rawBytes.io.out.ready := false.B
  baseBytes.io.out.ready := false.B
  tree.io.out.ready := false.B
  entropyBytes.io.out.ready := false.B

  switch(stateReg) {
    is(sHeader) {
      scalarByte.valid := header.io.out.valid
      scalarByte.bits := header.io.out.bits
      scalarByte.bits.frameEnd :=
        header.io.out.bits.frameEnd &&
          decisionReg.sampleCount === 0.U
      header.io.out.ready := scalarByte.ready
    }
    is(sRaw) {
      scalarByte.valid := rawBytes.io.out.valid
      scalarByte.bits := rawBytes.io.out.bits
      scalarByte.bits.frameStart := false.B
      rawBytes.io.out.ready := scalarByte.ready
    }
    is(sBases) {
      scalarByte.valid := baseBytes.io.out.valid
      scalarByte.bits := baseBytes.io.out.bits
      scalarByte.bits.frameStart := false.B
      scalarByte.bits.frameEnd := false.B
      baseBytes.io.out.ready := scalarByte.ready
    }
    is(sTree) {
      scalarByte.valid := tree.io.out.valid
      scalarByte.bits := tree.io.out.bits
      scalarByte.bits.frameStart := false.B
      scalarByte.bits.frameEnd := false.B
      tree.io.out.ready := scalarByte.ready
    }
    is(sEntropy) {
      scalarByte.valid := entropyBytes.io.out.valid
      scalarByte.bits := entropyBytes.io.out.bits
      scalarByte.bits.frameStart := false.B
      entropyBytes.io.out.ready := scalarByte.ready
    }
  }

  bytePacker.io.in <> scalarByte

  when(stateReg === sHeader && header.io.out.fire &&
      header.io.out.bits.frameEnd) {
    when(decisionReg.sampleCount === 0.U) {
      stateReg := sIdle
    }.elsewhen(decisionReg.raw) {
      stateReg := sRaw
    }.otherwise {
      stateReg := sBases
    }
  }
  when(stateReg === sRaw && rawBytes.io.out.fire &&
      rawBytes.io.out.bits.frameEnd) {
    stateReg := sIdle
  }
  when(stateReg === sBases && baseBytes.io.out.fire &&
      baseBytes.io.out.bits.frameEnd) {
    stateReg := sTree
  }
  when(stateReg === sTree && tree.io.out.fire &&
      tree.io.out.bits.frameEnd) {
    stateReg := sEntropy
  }
  when(stateReg === sEntropy && entropyBytes.io.out.fire &&
      entropyBytes.io.out.bits.frameEnd) {
    stateReg := sIdle
  }

  when(io.cfg.fire) {
    val frameCount = io.cfg.bits.frame.sourceItemCount
    val supported =
      io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.frame.inputCountKnown &&
        io.cfg.bits.frame.sourceCountKnown &&
        io.cfg.bits.frame.inputItemCount === frameCount &&
        frameCount <= maxFrameSamples.U &&
        io.cfg.bits.frame.elementBits === sampleBits.U &&
        io.cfg.bits.frame.signedData === signedData.B &&
        io.cfg.bits.frame.flags === 0.U &&
        io.cfg.bits.blockSize =/= 0.U &&
        io.cfg.bits.blockSize <= maxBlockSize.U

    configReg := io.cfg.bits
    expectedItemsReg := frameCount
    inputItemsReg := 0.U
    outputBytesReg := 0.U
    blockCountReg := 0.U
    schedulerCfgPendingReg := false.B
    retentionCfgPendingReg := false.B
    histogramCfgPendingReg := false.B
    counterHistogramPendingReg := false.B
    counterCodebookPendingReg := false.B
    candidatePendingReg := false.B
    candidateIssuedReg := false.B
    headerPendingReg := false.B
    treePendingReg := false.B
    prefixCodebookPendingReg := false.B
    entropyCfgPendingReg := false.B
    treeCapturedReg := false.B
    codebookCapturedReg := false.B
    firstPassDoneReg := frameCount === 0.U
    analysisFailedReg := false.B
    characterizationHistogramCompleteReg.foreach(_ := false.B)

    when(supported) {
      activeReg := true.B
      stateReg := sWaitDecision
      retentionCfgPendingReg := true.B
      schedulerCfgPendingReg := frameCount =/= 0.U
      histogramCfgPendingReg := frameCount =/= 0.U
    }.otherwise {
      activeReg := false.B
      stateReg := sIdle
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

  when(io.in.fire) {
    val nextItems = inputItemsReg + 1.U
    assert(io.in.bits.nSamples === 1.U,
      "BOH1 compressor: exactly one sample is required per beat")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "BOH1 compressor: frameStart must mark the first sample")
    assert(nextItems <= expectedItemsReg,
      "BOH1 compressor: input exceeds the configured count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "BOH1 compressor: frameEnd disagrees with configured count")
    inputItemsReg := nextItems
  }

  when(offsetEncoder.io.out.fire) {
    blockCountReg := blockCountReg + 1.U
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputItemsReg === expectedItemsReg,
        "BOH1 compressor: output ended before all samples arrived")
      assert(nextBytes ===
        headerBytes.U + decisionReg.payloadByteCount.pad(64),
        "BOH1 compressor: emitted byte count disagrees with header")
      activeReg := false.B
      stateReg := sIdle
      cleanupResetReg := true.B
      resultReg.frameId := configReg.frame.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputItemsReg
      resultReg.outputItems(0) := nextBytes
      resultReg.outputBytes(0) := nextBytes
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }
  }

  val fatalErrors = Seq(
    retention.io.error,
    header.io.error,
    tree.io.error,
    prefix.io.error,
    entropyBytes.io.error,
    rawBytes.io.error,
    baseBytes.io.error
  )
  val fatalErrorValid =
    fatalErrors.map(_.valid).reduce(_ || _)
  val fatalErrorStatus = MuxCase(
    StreamStatus.InternalError,
    fatalErrors.map(error => error.valid -> error.bits)
  )

  when(activeReg && fatalErrorValid) {
    activeReg := false.B
    stateReg := sIdle
    cleanupResetReg := true.B
    resultReg.frameId := configReg.frame.frameId
    resultReg.status := fatalErrorStatus
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItemsReg
    resultReg.outputItems(0) := outputBytesReg
    resultReg.outputBytes(0) := outputBytesReg
    resultReg.blockCount := blockCountReg
    resultValidReg := true.B
  }

  characterizationPhase.foreach { phase =>
    import BlockOffsetHuffmanCompressorPhase._
    val histogramComplete =
      characterizationHistogramCompleteReg.get

    phase := Idle.U
    when(resultValidReg) {
      phase := Result.U
    }.elsewhen(activeReg) {
      switch(stateReg) {
        is(sWaitDecision) {
          when(candidateIssuedReg) {
            phase := Decision.U
          }.elsewhen(!firstPassDoneReg) {
            phase := FirstPass.U
          }.elsewhen(!histogramComplete) {
            phase := HistogramFinalize.U
          }.elsewhen(!treeCapturedReg || !codebookCapturedReg) {
            phase := ArtifactBuild.U
          }.otherwise {
            phase := EntropySizing.U
          }
        }
        is(sHeader) {
          phase := Header.U
        }
        is(sRaw) {
          phase := RawReplay.U
        }
        is(sBases) {
          phase := BaseReplay.U
        }
        is(sTree) {
          phase := TreeEmit.U
        }
        is(sEntropy) {
          phase := EntropyReplay.U
        }
        is(sIdle) {
          // The scalar section may finish before BytePacker presents its final
          // bus beat. Keep those active cycles distinct from true idle time.
          phase := OutputDrain.U
        }
      }
    }
  }
}

/**
  * Emits the selected exact BOH1 UInt16 compressor.
  *
  * The sixteen-entry grouped histogram preserves the BOH1 byte stream and
  * validating inverse while reducing the measured first-pass service time. The
  * class defaults remain iterative so other typed profiles do not silently
  * change architecture; selection is explicit at this publication emitter.
  */
object EmitBlockOffsetHuffmanCompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanCompressor(
      sampleBits = 16,
      maxFrameSamples = 4096,
      maxBlockSize = 64,
      maxLeaves = 128,
      maxCodeBits = 32,
      outBytes = 4,
      signedData = false,
      useExplicitBlockRam = true,
      useIterativeHistogram = false,
      usePipelinedHistogram = false,
      useParentTableConverter = true,
      useGroupedHistogram = true,
      histogramGroupSize = 16
    ),
    Array("--target-dir", "build/block_offset_huffman_compressor_uint16")
  )
}

/**
  * Emits the exact iterative-histogram BOH1 UInt16 comparison baseline.
  *
  * This permanent emitter exists so the selected grouped implementation can be
  * compared against a reproducible byte-identical baseline after promotion.
  */
object EmitBlockOffsetHuffmanCompressorUInt16IterativeHistogram extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanCompressor(
      sampleBits = 16,
      maxFrameSamples = 4096,
      maxBlockSize = 64,
      maxLeaves = 128,
      maxCodeBits = 32,
      outBytes = 4,
      signedData = false,
      useExplicitBlockRam = true,
      useIterativeHistogram = true,
      usePipelinedHistogram = false,
      useParentTableConverter = true,
      useGroupedHistogram = false
    ),
    Array(
      "--target-dir",
      "build/block_offset_huffman_compressor_uint16_iterative_histogram"
    )
  )
}

/**
  * Emits the exact BOH1 UInt16 compressor with the shared two-phase histogram.
  *
  * This is an experimental, source-visible physical candidate. It changes no
  * stream bytes or error policy: only the implementation behind the canonical
  * sparse-histogram contract differs from the selected iterative recipe.
  */
object EmitBlockOffsetHuffmanCompressorUInt16PipelinedHistogram extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanCompressor(
      sampleBits = 16,
      maxFrameSamples = 4096,
      maxBlockSize = 64,
      maxLeaves = 128,
      maxCodeBits = 32,
      outBytes = 4,
      signedData = false,
      useExplicitBlockRam = true,
      useIterativeHistogram = false,
      usePipelinedHistogram = true,
      useParentTableConverter = true
    ),
    Array(
      "--target-dir",
      "build/block_offset_huffman_compressor_uint16_pipelined_histogram"
    )
  )
}

/** Emits the bounded-lookup exact-byte BOH1 UInt16 physical candidate. */
object EmitBlockOffsetHuffmanCompressorUInt16GroupedHistogram extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanCompressor(
      sampleBits = 16,
      maxFrameSamples = 4096,
      maxBlockSize = 64,
      maxLeaves = 128,
      maxCodeBits = 32,
      outBytes = 4,
      signedData = false,
      useExplicitBlockRam = true,
      useIterativeHistogram = false,
      usePipelinedHistogram = false,
      useParentTableConverter = true,
      useGroupedHistogram = true,
      histogramGroupSize = 8
    ),
    Array(
      "--target-dir",
      "build/block_offset_huffman_compressor_uint16_grouped_histogram"
    )
  )
}

/** Emits the narrower four-entry grouped BOH1 UInt16 physical candidate. */
object EmitBlockOffsetHuffmanCompressorUInt16Grouped4Histogram extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanCompressor(
      sampleBits = 16,
      maxFrameSamples = 4096,
      maxBlockSize = 64,
      maxLeaves = 128,
      maxCodeBits = 32,
      outBytes = 4,
      signedData = false,
      useExplicitBlockRam = true,
      useIterativeHistogram = false,
      usePipelinedHistogram = false,
      useParentTableConverter = true,
      useGroupedHistogram = true,
      histogramGroupSize = 4
    ),
    Array(
      "--target-dir",
      "build/block_offset_huffman_compressor_uint16_grouped4_histogram"
    )
  )
}

/** Emits the wider sixteen-entry grouped BOH1 UInt16 physical candidate. */
object EmitBlockOffsetHuffmanCompressorUInt16Grouped16Histogram extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanCompressor(
      sampleBits = 16,
      maxFrameSamples = 4096,
      maxBlockSize = 64,
      maxLeaves = 128,
      maxCodeBits = 32,
      outBytes = 4,
      signedData = false,
      useExplicitBlockRam = true,
      useIterativeHistogram = false,
      usePipelinedHistogram = false,
      useParentTableConverter = true,
      useGroupedHistogram = true,
      histogramGroupSize = 16
    ),
    Array(
      "--target-dir",
      "build/block_offset_huffman_compressor_uint16_grouped16_histogram"
    )
  )
}
