/*
 * ReMoZ | peh | PredictiveEscapeEntropyAnalyzer
 *
 * Builds exact sparse-Huffman artifacts from a retained PEH1 dense frame.
 * - Definitions: PredictiveEscapeEntropyAnalyzerBase,
 *   EmitPredictiveEscapeEntropyAnalyzerUInt16.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding._
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameReader

/** Common typed boundary shared by semantic and addressed analyzer variants. */
abstract class PredictiveEscapeEntropyAnalyzerBase(
    sampleBits: Int,
    maxFrameSamples: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends Module {
  protected val analyzerMetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new DenseSideStoredFrame(
      7,
      sampleBits,
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = analyzerMetadataBits
    )))
    val out = Decoupled(new PredictiveEscapeEntropyAnalysis(
      maxFrameSamples, maxCodeEntries, maxCodeBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })
}

/**
  * Builds exact sparse-Huffman artifacts from a retained PEH1 dense frame.
  *
  * Generic frame replay supplies the ordered seven-bit codes to the reusable
  * pipelined sparse histogram, iterative tree builder, parent-table codebook
  * converter, and exact frequency-times-code-length counter. The family layer
  * only validates PEH1's code-zero/side convention and preserves side count;
  * it does not implement a private histogram or Huffman algorithm.
  *
  * This bounded whole-record implementation is the semantic candidate oracle.
  * A production-depth top may replace its record transport with addressed RAM
  * while retaining this output contract and identical artifacts.
  */
class PredictiveEscapeEntropyAnalyzer(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127
) extends PredictiveEscapeEntropyAnalyzerBase(
  sampleBits, maxFrameSamples, maxCodeEntries, maxCodeBits) {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= math.max(1, maxCodeEntries - 1))

  private val metadataBits = PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val maxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val abortChildrenReg = RegInit(false.B)
  val activeReg = RegInit(false.B)
  val histogramHeldReg = RegInit(false.B)
  val histogramSentReg = RegInit(false.B)
  val codebookHeldReg = RegInit(false.B)
  val codebookSentReg = RegInit(false.B)
  val treeHeldReg = RegInit(false.B)
  val entropyHeldReg = RegInit(false.B)
  val sideCountReg = RegInit(0.U(log2Ceil(maxFrameSamples + 1).W))
  val histogramReg = Reg(new SparseSymbolHistogramRecord(
    7, maxFrameSamples, maxCodeEntries, frameIdBits = 16))
  val codebookReg = Reg(new HuffmanCodebook(
    7, maxFrameSamples, maxCodeEntries, maxCodeBits, frameIdBits = 16))
  val treeReg = Reg(new HuffmanTreeRecord(
    7, maxFrameSamples, maxCodeEntries, frameIdBits = 16))
  val entropyReg = Reg(new SparseHuffmanEntropyBitCountResult(
    maxFrameSamples, maxCodeEntries, maxCodeBits, frameIdBits = 16))

  val childReset = reset.asBool || abortChildrenReg
  private val reader = withReset(childReset) {
    Module(new DenseSideFrameReader(
      7, sampleBits, maxFrameSamples, maxFrameSamples,
      frameIdBits = 16, metadataBits = metadataBits))
  }
  private val histogram = withReset(childReset) {
    Module(new BoundedSparseSymbolHistogramPipelined(
      7, maxFrameSamples, maxCodeEntries, frameIdBits = 16))
  }
  private val builder = withReset(childReset) {
    Module(new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      7,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits = 16,
      useParentTableConverter = true
    ))
  }
  private val entropyCounter = withReset(childReset) {
    Module(new SparseHuffmanEntropyBitCount(
      7, maxFrameSamples, maxCodeEntries, maxCodeBits, frameIdBits = 16))
  }

  val incomingErrorBound = io.in.bits.metadata(31, 0)
  val incomingRestartInterval = io.in.bits.metadata(metadataBits - 1, 32)
  val configMalformed = io.in.bits.denseCount === 0.U ||
    io.in.bits.denseCount > maxFrameSamples.U ||
    incomingErrorBound === 0.U ||
    incomingErrorBound > maxError.U(32.W) ||
    incomingRestartInterval === 0.U ||
    incomingRestartInterval > io.in.bits.denseCount
  val codeSideMismatch = (0 until maxFrameSamples).map { index =>
    index.U < io.in.bits.denseCount &&
      (io.in.bits.denseNeedsSide(index) =/=
        (io.in.bits.denseData(index) === 0.U))
  }.reduce(_ || _)
  val semanticMismatch = configMalformed || codeSideMismatch
  val mayStart = !activeReg && !abortChildrenReg

  // The reader and histogram configuration accept one frame atomically.
  reader.io.in.valid := io.in.valid && !semanticMismatch && mayStart &&
    histogram.io.cfg.ready
  reader.io.in.bits := io.in.bits
  histogram.io.cfg.valid := io.in.valid && !semanticMismatch && mayStart &&
    reader.io.in.ready
  histogram.io.cfg.bits.frameId := io.in.bits.frameId
  histogram.io.cfg.bits.symbolCount := io.in.bits.denseCount
  io.in.ready := mayStart && Mux(
    io.in.valid && semanticMismatch,
    true.B,
    reader.io.in.ready && histogram.io.cfg.ready)
  val semanticError = io.in.fire && semanticMismatch

  // Metadata and side values are already retained in the input record; only
  // dense codes participate in the generic entropy analysis pass.
  reader.io.metadata.ready := true.B
  reader.io.side.ready := true.B
  histogram.io.in.valid := reader.io.dense.valid
  histogram.io.in.bits.symbol := reader.io.dense.bits.data
  histogram.io.in.bits.frameStart := reader.io.dense.bits.frameStart
  histogram.io.in.bits.frameEnd := reader.io.dense.bits.frameEnd
  reader.io.dense.ready := histogram.io.in.ready

  builder.io.in.valid := histogram.io.out.valid
  builder.io.in.bits := histogram.io.out.bits
  histogram.io.out.ready := builder.io.in.ready
  builder.io.codebook.ready := !codebookHeldReg
  builder.io.tree.ready := !treeHeldReg

  entropyCounter.io.histogram.valid :=
    histogramHeldReg && !histogramSentReg
  entropyCounter.io.histogram.bits := histogramReg
  entropyCounter.io.codebook.valid := codebookHeldReg && !codebookSentReg
  entropyCounter.io.codebook.bits := codebookReg
  entropyCounter.io.out.ready := !entropyHeldReg

  io.out.valid := activeReg && histogramHeldReg && codebookHeldReg &&
    treeHeldReg && entropyHeldReg
  io.out.bits.frameId := histogramReg.frameId
  io.out.bits.sampleCount := histogramReg.symbolCount
  io.out.bits.sideCount := sideCountReg
  io.out.bits.entropyBitCount := entropyReg.bitCount
  io.out.bits.codebook := codebookReg
  io.out.bits.tree := treeReg
  io.busy := activeReg

  val childErrors = Seq(
    reader.io.error,
    histogram.io.error,
    builder.io.error,
    entropyCounter.io.error
  )
  val childError = childErrors.map(_.valid).reduce(_ || _)
  io.error.valid := semanticError || childError
  io.error.bits := Mux(
    semanticError,
    Mux(configMalformed,
      StreamStatus.UnsupportedConfig,
      StreamStatus.MalformedStream),
    MuxCase(
      StreamStatus.InternalError,
      childErrors.map(error => error.valid -> error.bits)))

  abortChildrenReg := false.B
  when(io.in.fire && !semanticMismatch) {
    activeReg := true.B
    sideCountReg := io.in.bits.sideCount
    histogramHeldReg := false.B
    histogramSentReg := false.B
    codebookHeldReg := false.B
    codebookSentReg := false.B
    treeHeldReg := false.B
    entropyHeldReg := false.B
  }
  when(histogram.io.out.fire) {
    histogramReg := histogram.io.out.bits
    histogramHeldReg := true.B
  }
  when(builder.io.codebook.fire) {
    codebookReg := builder.io.codebook.bits
    codebookHeldReg := true.B
  }
  when(builder.io.tree.fire) {
    treeReg := builder.io.tree.bits
    treeHeldReg := true.B
  }
  when(entropyCounter.io.histogram.fire) {
    histogramSentReg := true.B
  }
  when(entropyCounter.io.codebook.fire) {
    codebookSentReg := true.B
  }
  when(entropyCounter.io.out.fire) {
    entropyReg := entropyCounter.io.out.bits
    entropyHeldReg := true.B
  }
  when(io.out.fire) {
    activeReg := false.B
    histogramHeldReg := false.B
    histogramSentReg := false.B
    codebookHeldReg := false.B
    codebookSentReg := false.B
    treeHeldReg := false.B
    entropyHeldReg := false.B
  }
  when(childError) {
    abortChildrenReg := true.B
    activeReg := false.B
    histogramHeldReg := false.B
    histogramSentReg := false.B
    codebookHeldReg := false.B
    codebookSentReg := false.B
    treeHeldReg := false.B
    entropyHeldReg := false.B
  }
}

/** Emits a bounded UInt16 PEH1 entropy-analysis reference composition. */
object EmitPredictiveEscapeEntropyAnalyzerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeEntropyAnalyzer(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    ),
    Array("--target-dir", "build/predictive_escape_entropy_analyzer_u16")
  )
}
