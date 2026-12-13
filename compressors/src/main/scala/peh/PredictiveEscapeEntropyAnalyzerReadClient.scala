/*
 * ReMoZ | peh | PredictiveEscapeEntropyAnalyzerReadClient
 *
 * - Inputs: descriptor (DenseSideFrameMetadata), denseIn (DenseSideDenseBeat).
 * - Outputs: denseRead (UInt), out (PredictiveEscapeEntropyAnalysis), error
 *   (StreamStatus), busy (Bool).
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding._
import modularhwcomp.protocol._

/**
  * PEH1 entropy-analysis client for a shared addressed dense/side frame store.
  *
  * Unlike [[PredictiveEscapeEntropyAnalyzerAddressed]], this module does not
  * accept or recapture a frame-wide `DenseSideStoredFrame`. It consumes the
  * store's scalar descriptor, requests dense entries sequentially, and feeds
  * the unchanged reusable histogram, Huffman builder, and exact entropy-bit
  * counter. Side values are not reread: their validated cardinality is already
  * present in the descriptor.
  *
  * The client deliberately does not release the store. A parent scheduler may
  * retain the same frame for fixed-width or Huffman payload serialization and
  * release it only after every selected consumer has completed.
  */
class PredictiveEscapeEntropyAnalyzerReadClient(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= math.max(1, maxCodeEntries - 1))

  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val AddressBits = log2Ceil(maxFrameSamples)
  private val MaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = MetadataBits
    )))
    val denseRead = Decoupled(UInt(AddressBits.W))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(7)))
    val out = Decoupled(new PredictiveEscapeEntropyAnalysis(
      maxFrameSamples, maxCodeEntries, maxCodeBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  val abortChildrenReg = RegInit(false.B)
  val activeReg = RegInit(false.B)
  val requestCountReg = RegInit(0.U(CountBits.W))
  val responseCountReg = RegInit(0.U(CountBits.W))
  val escapeCountReg = RegInit(0.U(CountBits.W))
  val frameIdReg = Reg(UInt(16.W))
  val sampleCountReg = Reg(UInt(CountBits.W))
  val sideCountReg = Reg(UInt(CountBits.W))

  val histogramHeldReg = RegInit(false.B)
  val histogramSentReg = RegInit(false.B)
  val codebookHeldReg = RegInit(false.B)
  val codebookSentReg = RegInit(false.B)
  val treeHeldReg = RegInit(false.B)
  val entropyHeldReg = RegInit(false.B)
  val histogramReg = Reg(new SparseSymbolHistogramRecord(
    7, maxFrameSamples, maxCodeEntries, frameIdBits = 16))
  val codebookReg = Reg(new HuffmanCodebook(
    7, maxFrameSamples, maxCodeEntries, maxCodeBits, frameIdBits = 16))
  val treeReg = Reg(new HuffmanTreeRecord(
    7, maxFrameSamples, maxCodeEntries, frameIdBits = 16))
  val entropyReg = Reg(new SparseHuffmanEntropyBitCountResult(
    maxFrameSamples, maxCodeEntries, maxCodeBits, frameIdBits = 16))

  val childReset = reset.asBool || abortChildrenReg
  private val histogram = withReset(childReset) {
    Module(new BoundedSparseSymbolHistogramPipelined(
      7,
      maxFrameSamples,
      maxCodeEntries,
      frameIdBits = 16,
      useOneHotMatchCommit = true))
  }
  private val builder = withReset(childReset) {
    Module(new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      7,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits = 16,
      useParentTableConverter = true,
      trustCanonicalHistogram = true
    ))
  }
  private val entropyCounter = withReset(childReset) {
    Module(new SparseHuffmanEntropyBitCount(
      7, maxFrameSamples, maxCodeEntries, maxCodeBits, frameIdBits = 16))
  }

  val incomingErrorBound = io.descriptor.bits.metadata(31, 0)
  val incomingRestartInterval =
    io.descriptor.bits.metadata(MetadataBits - 1, 32)
  val descriptorMalformed =
    io.descriptor.bits.denseCount === 0.U ||
      io.descriptor.bits.denseCount > maxFrameSamples.U ||
      io.descriptor.bits.sideCount > io.descriptor.bits.denseCount ||
      incomingErrorBound === 0.U ||
      incomingErrorBound > MaxError.U(32.W) ||
      incomingRestartInterval === 0.U ||
      incomingRestartInterval > io.descriptor.bits.denseCount
  val mayStart = !activeReg && !abortChildrenReg

  // The histogram configuration and descriptor are accepted atomically. An
  // invalid scalar descriptor is consumed locally without issuing a read.
  histogram.io.cfg.valid :=
    io.descriptor.valid && mayStart && !descriptorMalformed
  histogram.io.cfg.bits.frameId := io.descriptor.bits.frameId
  histogram.io.cfg.bits.symbolCount := io.descriptor.bits.denseCount
  io.descriptor.ready := mayStart && Mux(
    io.descriptor.valid && descriptorMalformed,
    true.B,
    histogram.io.cfg.ready
  )
  val descriptorError = io.descriptor.fire && descriptorMalformed

  // Requests are strictly sequential. The store owns physical read latency
  // and permits only one outstanding request; this client therefore remains
  // correct for both inferred and explicit memories without latency guesses.
  io.denseRead.valid :=
    activeReg && !abortChildrenReg && requestCountReg < sampleCountReg
  io.denseRead.bits := requestCountReg(AddressBits - 1, 0)

  val responseExpectedStart = responseCountReg === 0.U
  val responseCountNext = responseCountReg + 1.U
  val responseExpectedEnd = responseCountNext === sampleCountReg
  val responseEscape = io.denseIn.bits.data === 0.U
  val escapeCountNext = escapeCountReg + responseEscape.asUInt
  val responseSemanticError = io.denseIn.valid && activeReg && (
    responseCountReg >= sampleCountReg ||
      io.denseIn.bits.frameStart =/= responseExpectedStart ||
      io.denseIn.bits.frameEnd =/= responseExpectedEnd ||
      io.denseIn.bits.needsSide =/= responseEscape ||
      (responseExpectedEnd && escapeCountNext =/= sideCountReg)
  )

  histogram.io.in.valid :=
    io.denseIn.valid && activeReg && !responseSemanticError
  histogram.io.in.bits.symbol := io.denseIn.bits.data
  histogram.io.in.bits.frameStart := io.denseIn.bits.frameStart
  histogram.io.in.bits.frameEnd := io.denseIn.bits.frameEnd
  io.denseIn.ready := activeReg && Mux(
    responseSemanticError,
    true.B,
    histogram.io.in.ready
  )
  val responseError = io.denseIn.fire && responseSemanticError

  builder.io.in.valid := histogram.io.out.valid
  builder.io.in.bits := histogram.io.out.bits
  histogram.io.out.ready := builder.io.in.ready
  builder.io.codebook.ready := true.B
  builder.io.tree.ready := true.B

  entropyCounter.io.histogram.valid :=
    histogramHeldReg && !histogramSentReg
  entropyCounter.io.histogram.bits := histogramReg
  entropyCounter.io.codebook.valid :=
    codebookHeldReg && !codebookSentReg
  entropyCounter.io.codebook.bits := codebookReg
  entropyCounter.io.out.ready := !entropyHeldReg

  // Both builder artifacts are captured because the tree-to-codebook builder
  // couples their transfers. Constant ready signals are safe because each
  // output is produced once per frame, and avoid feeding held flags back into
  // the clock enable of every artifact bit.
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
    histogram.io.error,
    builder.io.error,
    entropyCounter.io.error
  )
  val childError = childErrors.map(_.valid).reduce(_ || _)
  io.error.valid := descriptorError || responseError || childError
  io.error.bits := Mux(
    descriptorError,
    StreamStatus.UnsupportedConfig,
    Mux(
      responseError,
      StreamStatus.ProtocolViolation,
      MuxCase(
        StreamStatus.InternalError,
        childErrors.map(error => error.valid -> error.bits)
      )
    )
  )

  abortChildrenReg := false.B
  when(io.descriptor.fire && !descriptorMalformed) {
    activeReg := true.B
    requestCountReg := 0.U
    responseCountReg := 0.U
    escapeCountReg := 0.U
    frameIdReg := io.descriptor.bits.frameId
    sampleCountReg := io.descriptor.bits.denseCount
    codebookHeldReg := false.B
    sideCountReg := io.descriptor.bits.sideCount
    histogramHeldReg := false.B
    histogramSentReg := false.B
    codebookSentReg := false.B
    treeHeldReg := false.B
    entropyHeldReg := false.B
  }
  when(io.denseRead.fire) {
    requestCountReg := requestCountReg + 1.U
  }
  when(io.denseIn.fire && !responseSemanticError) {
    responseCountReg := responseCountNext
    escapeCountReg := escapeCountNext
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
  when(responseError || childError) {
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

/** Emits the production-capacity PEH1 addressed analysis client. */
object EmitPredictiveEscapeEntropyAnalyzerReadClientUInt16_4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeEntropyAnalyzerReadClient(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_entropy_analyzer_read_client_uint16_4096"
    )
  )
}
