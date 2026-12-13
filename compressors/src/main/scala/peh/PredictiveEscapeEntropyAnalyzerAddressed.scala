/*
 * ReMoZ | peh | PredictiveEscapeEntropyAnalyzerAddressed
 *
 * Addressed-storage physical variant of PredictiveEscapeEntropyAnalyzer.
 * - RTL emitter: EmitPredictiveEscapeEntropyAnalyzerAddressedUInt16.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding._
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameReaderAddressed

/**
  * Addressed-storage physical variant of [[PredictiveEscapeEntropyAnalyzer]].
  *
  * The semantic analyzer validates a complete record with parallel vector
  * logic and then copies it into a register-backed reader. This implementation
  * instead holds the upstream Decoupled record stable, scans it once into
  * synchronous dense/side memories, and publishes no metadata or symbols until
  * every padding, cardinality, and PEH1 code-zero check has passed. The exact
  * histogram, tree, codebook, and entropy-bit modules are unchanged.
  *
  * Capture adds bounded frame-local latency but removes a wide dynamic record
  * copy from the analysis boundary. The reference analyzer remains available
  * as the zero-capture-latency semantic oracle.
  */
class PredictiveEscapeEntropyAnalyzerAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val useExplicitBlockRam: Boolean = false
) extends PredictiveEscapeEntropyAnalyzerBase(
  sampleBits, maxFrameSamples, maxCodeEntries, maxCodeBits) {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= math.max(1, maxCodeEntries - 1))

  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val MaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val abortChildrenReg = RegInit(false.B)
  val captureBusyReg = RegInit(false.B)
  val activeReg = RegInit(false.B)
  val histogramHeldReg = RegInit(false.B)
  val histogramSentReg = RegInit(false.B)
  val codebookHeldReg = RegInit(false.B)
  val codebookSentReg = RegInit(false.B)
  val treeHeldReg = RegInit(false.B)
  val entropyHeldReg = RegInit(false.B)
  val sideCountReg = RegInit(0.U(CountBits.W))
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
    Module(new DenseSideFrameReaderAddressed(
      7,
      sampleBits,
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = MetadataBits,
      sideSentinel = Some(0),
      useExplicitBlockRam = useExplicitBlockRam
    ))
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
  val incomingRestartInterval = io.in.bits.metadata(MetadataBits - 1, 32)
  val configMalformed =
    io.in.bits.denseCount === 0.U ||
      io.in.bits.denseCount > maxFrameSamples.U ||
      incomingErrorBound === 0.U ||
      incomingErrorBound > MaxError.U(32.W) ||
      incomingRestartInterval === 0.U ||
      incomingRestartInterval > io.in.bits.denseCount
  val mayCapture = !activeReg && !abortChildrenReg
  val semanticError = io.in.valid && mayCapture && configMalformed

  // A valid producer keeps the record stable until the final addressed write
  // is accepted. Invalid scalar configuration is consumed without starting a
  // memory transaction.
  reader.io.in.valid := io.in.valid && mayCapture && !configMalformed
  reader.io.in.bits := io.in.bits
  io.in.ready := mayCapture && Mux(
    io.in.valid && configMalformed,
    true.B,
    reader.io.in.ready
  )

  // Only validated metadata can configure the histogram. Dense replay starts
  // after this atomic handshake; side values are drained because the analysis
  // result needs only their already-validated count.
  histogram.io.cfg.valid := activeReg && reader.io.metadata.valid
  histogram.io.cfg.bits.frameId := reader.io.metadata.bits.frameId
  histogram.io.cfg.bits.symbolCount := reader.io.metadata.bits.denseCount
  reader.io.metadata.ready := activeReg && histogram.io.cfg.ready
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
  entropyCounter.io.codebook.valid :=
    codebookHeldReg && !codebookSentReg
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
  io.busy := captureBusyReg || activeReg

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
    StreamStatus.UnsupportedConfig,
    MuxCase(
      StreamStatus.InternalError,
      childErrors.map(error => error.valid -> error.bits)
    )
  )

  abortChildrenReg := false.B
  when(io.in.valid && mayCapture && !configMalformed) {
    captureBusyReg := true.B
  }
  when(io.in.fire && !configMalformed) {
    captureBusyReg := false.B
    activeReg := true.B
    histogramHeldReg := false.B
    histogramSentReg := false.B
    codebookHeldReg := false.B
    codebookSentReg := false.B
    treeHeldReg := false.B
    entropyHeldReg := false.B
  }
  when(reader.io.metadata.fire) {
    sideCountReg := reader.io.metadata.bits.sideCount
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
  when(semanticError || childError) {
    abortChildrenReg := true.B
    captureBusyReg := false.B
    activeReg := false.B
    histogramHeldReg := false.B
    histogramSentReg := false.B
    codebookHeldReg := false.B
    codebookSentReg := false.B
    treeHeldReg := false.B
    entropyHeldReg := false.B
  }
}

/** Emits the explicit-memory UInt16 addressed analyzer for characterization. */
object EmitPredictiveEscapeEntropyAnalyzerAddressedUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeEntropyAnalyzerAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      useExplicitBlockRam = true
    ),
    Array("--target-dir", "build/predictive_escape_entropy_analyzer_addressed_u16")
  )
}
