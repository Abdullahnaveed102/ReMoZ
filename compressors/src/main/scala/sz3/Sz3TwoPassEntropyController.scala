/*
 * ReMoZ | sz3 | Sz3TwoPassEntropyController
 *
 * - Inputs: cfg (SparseSymbolHistogramConfig), in (Sz3QuantizationIndex).
 * - Outputs: codebook, tree, replay, busy, error.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.coding._
import modularhwcomp.infrastructure.SynchronousScalarFifo
import modularhwcomp.protocol._
import modularhwcomp.storage.{DenseSideFrameReader, DenseSideFrameWriter}

/**
  * Production bounded controller for SZ3's two-pass entropy boundary.
  *
  * Pass one atomically sends every quantization index to a sparse histogram
  * and shared dense-frame storage. Absolute index values are retained, so a
  * frame may mix unpredictable index zero with centered predictable indices
  * without allocating their numeric gap. The generated codebook and tree may
  * be accepted independently; replay starts only after both are accepted.
  *
  * This module intentionally stops at entropy symbols. Prefix coding and the
  * SZ3-specific tree/byte serializers remain independently replaceable.
  * The iterative builder, two-phase histogram, and parent-table converter are
  * independent elaboration-time recipe choices. They trade frame latency or
  * symbol initiation interval for shorter registered paths while exposing the
  * same artifacts and serialized SZ3 bytes.
  */
class Sz3TwoPassEntropyController(
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16,
    val useIterativeHuffmanBuilder: Boolean = false,
    val usePipelinedSparseHistogram: Boolean = false,
    val useParentTableCodebookConverter: Boolean = false,
    val useEagerCaptureDenseSideReader: Boolean = false,
    val useExplicitBlockRamSymbolReplayStorage: Boolean = false
) extends Module {
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSymbols)
  require(maxCodeBits >= 1 &&
    (useParentTableCodebookConverter ||
      maxCodeBits >= math.max(1, maxCodeEntries - 1)))
  require(!useParentTableCodebookConverter || useIterativeHuffmanBuilder)

  private val symbolBits = Sz3IntConstants.QuantIndexBits
  private val metadataBits = 1
  private val countBits = log2Ceil(maxFrameSymbols + 1)
  private val physicalSymbolStorageDepth = math.max(2, maxFrameSymbols)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseSymbolHistogramConfig(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new Sz3QuantizationIndex))
    val codebook = Decoupled(new HuffmanCodebook(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    ))
    val tree = Decoupled(new HuffmanTreeRecord(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    ))
    val replay = Decoupled(new Sz3QuantizationIndex)
    val busy = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  // Common wires keep the recipe choice invisible to all downstream logic.
  val histogramCfgValid = Wire(Bool())
  val histogramCfgReady = Wire(Bool())
  val histogramCfgBits = Wire(new SparseSymbolHistogramConfig(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  ))
  val histogramInValid = Wire(Bool())
  val histogramInReady = Wire(Bool())
  val histogramInBits = Wire(new EntropySymbolBeat(symbolBits))
  val histogramOutValid = Wire(Bool())
  val histogramOutReady = Wire(Bool())
  val histogramOutBits = Wire(new SparseSymbolHistogramRecord(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  ))
  val histogramError = Wire(Valid(StreamStatus()))

  if (usePipelinedSparseHistogram) {
    val histogram = withReset(childReset) {
      Module(new BoundedSparseSymbolHistogramPipelined(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        frameIdBits
      ))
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
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        frameIdBits
      ))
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

  val builderError = Wire(Valid(StreamStatus()))
  if (useIterativeHuffmanBuilder) {
    // Frequency-oriented recipe: registered scan, identical artifacts.
    val builder = withReset(childReset) {
      Module(new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits,
        useParentTableConverter = useParentTableCodebookConverter
      ))
    }
    builder.io.in.valid := histogramOutValid
    builder.io.in.bits := histogramOutBits
    histogramOutReady := builder.io.in.ready
    io.codebook <> builder.io.codebook
    io.tree <> builder.io.tree
    builderError.valid := builder.io.error.valid
    builderError.bits := builder.io.error.bits
  } else {
    // Latency-oriented compatibility recipe: original combinational scan.
    val builder = withReset(childReset) {
      Module(new BoundedSparseHuffmanBuildArtifactBuilder(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits
      ))
    }
    builder.io.in.valid := histogramOutValid
    builder.io.in.bits := histogramOutBits
    histogramOutReady := builder.io.in.ready
    io.codebook <> builder.io.codebook
    io.tree <> builder.io.tree
    builderError.valid := builder.io.error.valid
    builderError.bits := builder.io.error.bits
  }
  // The original dense/side record is retained as the compact semantic
  // reference. Since this boundary contains only dense quantization indices,
  // the scalable recipe stores the same ordered symbols in the shared
  // synchronous FIFO and regenerates frame markers during replay.
  val writer =
    if (useExplicitBlockRamSymbolReplayStorage) None
    else Some(withReset(childReset) {
      Module(new DenseSideFrameWriter(
        symbolBits,
        sideBits = 1,
        maxFrameSymbols,
        maxSideItems = 1,
        frameIdBits,
        metadataBits
      ))
    })
  val reader =
    if (useExplicitBlockRamSymbolReplayStorage) None
    else Some(withReset(childReset) {
      Module(new DenseSideFrameReader(
        symbolBits,
        sideBits = 1,
        maxFrameSymbols,
        maxSideItems = 1,
        frameIdBits,
        metadataBits,
        captureBeforeValidation = useEagerCaptureDenseSideReader
      ))
    })
  val symbolReplayStorage =
    if (useExplicitBlockRamSymbolReplayStorage)
      Some(withReset(childReset) {
        Module(new SynchronousScalarFifo(
          physicalSymbolStorageDepth,
          dataBits = symbolBits,
          responseDepth = 3,
          useExplicitBlockRam = true
        ))
      })
    else None

  val busyReg = RegInit(false.B)
  val collectingReg = RegInit(false.B)
  val codebookAcceptedReg = RegInit(false.B)
  val treeAcceptedReg = RegInit(false.B)
  val configuredSymbolCountReg = RegInit(0.U(countBits.W))
  val collectedSymbolCountReg = RegInit(0.U(countBits.W))
  val replayedSymbolCountReg = RegInit(0.U(countBits.W))

  val storageConfigReady = writer
    .map(_.io.cfg.ready)
    .getOrElse(symbolReplayStorage.get.io.count === 0.U)
  val bothConfigReady =
    histogramCfgReady && storageConfigReady
  histogramCfgValid :=
    io.cfg.valid && !busyReg && !pipelineResetReg &&
      storageConfigReady
  histogramCfgBits := io.cfg.bits
  writer.foreach { storage =>
    storage.io.cfg.valid :=
      io.cfg.valid && !busyReg && !pipelineResetReg &&
        histogramCfgReady
    storage.io.cfg.bits.frameId := io.cfg.bits.frameId
    storage.io.cfg.bits.denseCount := io.cfg.bits.symbolCount
    storage.io.cfg.bits.metadata := 0.U
  }
  io.cfg.ready :=
    !busyReg && !pipelineResetReg && bothConfigReady

  val storageInputReady = writer
    .map(_.io.dense.ready)
    .getOrElse(symbolReplayStorage.get.io.enq.ready)
  val bothInputReady =
    collectingReg && histogramInReady && storageInputReady
  histogramInValid :=
    io.in.valid && collectingReg && storageInputReady
  histogramInBits.symbol := io.in.bits.quantIndex
  histogramInBits.frameStart := io.in.bits.frameStart
  histogramInBits.frameEnd := io.in.bits.frameEnd
  writer.foreach { storage =>
    storage.io.dense.valid :=
      io.in.valid && collectingReg && histogramInReady
    storage.io.dense.bits.data := io.in.bits.quantIndex
    storage.io.dense.bits.needsSide := false.B
    storage.io.dense.bits.frameStart := io.in.bits.frameStart
    storage.io.dense.bits.frameEnd := io.in.bits.frameEnd
    storage.io.side.valid := false.B
    storage.io.side.bits.data := 0.U
  }
  symbolReplayStorage.foreach { storage =>
    storage.io.enq.valid :=
      io.in.valid && collectingReg && histogramInReady
    storage.io.enq.bits := io.in.bits.quantIndex
  }
  io.in.ready := bothInputReady

  val codebookAcceptedNext =
    codebookAcceptedReg || io.codebook.fire
  val treeAcceptedNext =
    treeAcceptedReg || io.tree.fire
  val artifactsAccepted =
    codebookAcceptedNext && treeAcceptedNext

  if (useExplicitBlockRamSymbolReplayStorage) {
    val storage = symbolReplayStorage.get
    val mayReplay = artifactsAccepted && !collectingReg
    io.replay.valid := storage.io.deq.valid && mayReplay
    io.replay.bits.quantIndex := storage.io.deq.bits
    io.replay.bits.frameStart := replayedSymbolCountReg === 0.U
    io.replay.bits.frameEnd :=
      replayedSymbolCountReg + 1.U === configuredSymbolCountReg
    storage.io.deq.ready := io.replay.ready && mayReplay
  } else {
    val storageWriter = writer.get
    val storageReader = reader.get
    storageReader.io.in.valid :=
      storageWriter.io.out.valid && artifactsAccepted
    storageReader.io.in.bits := storageWriter.io.out.bits
    storageWriter.io.out.ready :=
      storageReader.io.in.ready && artifactsAccepted
    storageReader.io.metadata.ready := true.B
    storageReader.io.side.ready := true.B

    io.replay.valid := storageReader.io.dense.valid
    io.replay.bits.quantIndex := storageReader.io.dense.bits.data
    io.replay.bits.frameStart := storageReader.io.dense.bits.frameStart
    io.replay.bits.frameEnd := storageReader.io.dense.bits.frameEnd
    storageReader.io.dense.ready := io.replay.ready
  }

  io.busy := busyReg
  val storageErrors = writer.map(_.io.error).toSeq ++
    reader.map(_.io.error).toSeq
  val errors = Seq(
    histogramError,
    builderError
  ) ++ storageErrors
  val anyError = errors.map(_.valid).reduce(_ || _)
  io.error.valid := anyError
  io.error.bits := MuxCase(
    StreamStatus.InternalError,
    errors.map(error => error.valid -> error.bits)
  )

  when(io.cfg.fire) {
    busyReg := true.B
    collectingReg := true.B
    codebookAcceptedReg := false.B
    treeAcceptedReg := false.B
    configuredSymbolCountReg := io.cfg.bits.symbolCount
    collectedSymbolCountReg := 0.U
    replayedSymbolCountReg := 0.U
  }

  when(io.in.fire) {
    collectedSymbolCountReg := collectedSymbolCountReg + 1.U
  }
  when(io.in.fire && io.in.bits.frameEnd) {
    collectingReg := false.B
  }
  when(io.codebook.fire) {
    codebookAcceptedReg := true.B
  }
  when(io.tree.fire) {
    treeAcceptedReg := true.B
  }
  writer.foreach { storage =>
    when(storage.io.out.fire) {
      codebookAcceptedReg := false.B
      treeAcceptedReg := false.B
    }
  }
  when(io.replay.fire) {
    replayedSymbolCountReg := replayedSymbolCountReg + 1.U
    symbolReplayStorage.foreach { storage =>
      when(replayedSymbolCountReg === 0.U) {
        assert(storage.io.count === configuredSymbolCountReg,
          "symbol replay storage count must match configured frame count")
        assert(collectedSymbolCountReg === configuredSymbolCountReg,
          "collected symbol count must match configured frame count")
      }
    }
  }
  when(io.replay.fire && io.replay.bits.frameEnd) {
    busyReg := false.B
  }
  when(anyError) {
    pipelineResetReg := true.B
    busyReg := false.B
    collectingReg := false.B
    codebookAcceptedReg := false.B
    treeAcceptedReg := false.B
    configuredSymbolCountReg := 0.U
    collectedSymbolCountReg := 0.U
    replayedSymbolCountReg := 0.U
  }
}

object EmitSz3TwoPassEntropyController extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TwoPassEntropyController(64, 16, 16),
    Array("--target-dir", "build/sz3_two_pass_entropy_controller")
  )
}

/** Emits the frequency-oriented SZ3 two-pass entropy recipe. */
object EmitSz3TwoPassEntropyControllerIterative extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TwoPassEntropyController(
      64, 16, 16, useIterativeHuffmanBuilder = true),
    Array("--target-dir", "build/sz3_two_pass_entropy_controller_iterative")
  )
}

/** Emits the iterative-tree, two-phase-histogram SZ3 timing recipe. */
object EmitSz3TwoPassEntropyControllerIterativePipelinedHistogram
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TwoPassEntropyController(
      64,
      16,
      16,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true
    ),
    Array(
      "--target-dir",
      "build/sz3_two_pass_entropy_controller_iterative_pipelined_histogram"
    )
  )
}


/** Emits the complete measured SZ3 entropy timing recipe. */
object EmitSz3TwoPassEntropyControllerParentTable extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TwoPassEntropyController(
      64,
      16,
      16,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true
    ),
    Array(
      "--target-dir",
      "build/sz3_two_pass_entropy_controller_parent_table"
    )
  )
}


/** Emits the SZ3 recipe with eager dense/side input-register capture. */
object EmitSz3TwoPassEntropyControllerEagerDenseSideReader extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TwoPassEntropyController(
      64,
      16,
      16,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true
    ),
    Array(
      "--target-dir",
      "build/sz3_two_pass_entropy_controller_eager_dense_side_reader"
    )
  )
}
