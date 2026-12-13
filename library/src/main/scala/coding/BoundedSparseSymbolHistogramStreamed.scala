/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramStreamed
 *
 * - Inputs: cfg (SparseSymbolHistogramConfig), in (EntropySymbolBeat).
 * - Outputs: summary, out, error, busy.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Timing-oriented sparse histogram with only narrow public outputs.
  *
  * Counting retains the exact sorted, iterative algorithm used by
  * BoundedSparseSymbolHistogramIterative: one registered indexed read and
  * comparison per scan step, followed by a one-lane frequency update or
  * insertion shift. After the frame is complete, a scalar summary is published
  * first and the active symbol/frequency entries follow in ascending-symbol
  * order. No frame-wide Vec crosses this reusable module boundary.
  *
  * Configuration clearing, input validation, capacity detection, output
  * backpressure, and recovery are exact. The variable per-symbol latency is an
  * explicit area/timing tradeoff rather than a fixed initiation interval.
  */
class BoundedSparseSymbolHistogramStreamed(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxEntries >= 1 && maxEntries <= maxFrameSymbols)
  require(maxEntries <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  private val SymbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val EntryCountBits = log2Ceil(maxEntries + 1)
  private val EntryIndexBits = math.max(1, log2Ceil(maxEntries))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseSymbolHistogramConfig(
      symbolBits, maxFrameSymbols, maxEntries, frameIdBits
    )))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val summary = Decoupled(new SparseSymbolHistogramSummary(
      symbolBits, maxFrameSymbols, maxEntries, frameIdBits
    ))
    val out = Decoupled(new SparseSymbolFrequencyBeat(
      symbolBits, maxFrameSymbols, maxEntries
    ))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  val Seq(
    sIdle,
    sClear,
    sAccept,
    sScanLoad,
    sScanCheck,
    sShift,
    sWriteMatch,
    sWriteInsert,
    sEmitSummary,
    sEmitEntries
  ) = Enum(10)
  val stateReg = RegInit(sIdle)

  val frameIdReg = Reg(UInt(frameIdBits.W))
  val symbolCountReg = Reg(UInt(SymbolCountBits.W))
  val seenReg = RegInit(0.U(SymbolCountBits.W))
  val entryCountReg = RegInit(0.U(EntryCountBits.W))
  val symbolReg =
    RegInit(VecInit(Seq.fill(maxEntries)(0.U(symbolBits.W))))
  val frequencyReg =
    RegInit(VecInit(Seq.fill(maxEntries)(0.U(SymbolCountBits.W))))

  val clearIndexReg = RegInit(0.U(EntryIndexBits.W))
  val scanIndexReg = RegInit(0.U(EntryIndexBits.W))
  val scanSymbolReg = RegInit(0.U(symbolBits.W))
  val scanLastReg = RegInit(false.B)
  val shiftSourceIndexReg = RegInit(0.U(EntryIndexBits.W))
  val pendingIndexReg = RegInit(0.U(EntryIndexBits.W))
  val pendingSymbolReg = RegInit(0.U(symbolBits.W))
  val pendingLastReg = RegInit(false.B)
  val emitIndexReg = RegInit(0.U(EntryIndexBits.W))

  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.InternalError)

  val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U

  io.cfg.ready := stateReg === sIdle
  io.in.ready := stateReg === sAccept

  val finalEntryIndex =
    (entryCountReg - 1.U)(EntryIndexBits - 1, 0)
  val firstSymbolWide = Cat(0.U(1.W), symbolReg(0))
  val finalSymbolWide = Cat(0.U(1.W), symbolReg(finalEntryIndex))

  io.summary.valid := stateReg === sEmitSummary
  io.summary.bits.frameId := frameIdReg
  io.summary.bits.symbolCount := symbolCountReg
  io.summary.bits.entryCount := entryCountReg
  io.summary.bits.symbolOffset := symbolReg(0)
  io.summary.bits.stateNum :=
    finalSymbolWide - firstSymbolWide + 2.U

  io.out.valid := stateReg === sEmitEntries
  io.out.bits.index := emitIndexReg
  io.out.bits.entry.symbol := symbolReg(emitIndexReg)
  io.out.bits.entry.frequency := frequencyReg(emitIndexReg)
  io.out.bits.frameStart := emitIndexReg === 0.U
  io.out.bits.frameEnd := emitIndexReg === finalEntryIndex

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= sIdle
  errorValidReg := false.B

  def abort(status: StreamStatus.Type): Unit = {
    stateReg := sIdle
    seenReg := 0.U
    entryCountReg := 0.U
    emitIndexReg := 0.U
    errorValidReg := true.B
    errorStatusReg := status
  }

  def finishPending(): Unit = {
    when(pendingLastReg) {
      emitIndexReg := 0.U
      stateReg := sEmitSummary
    }.otherwise {
      stateReg := sAccept
    }
  }

  when(io.cfg.fire) {
    seenReg := 0.U
    entryCountReg := 0.U
    clearIndexReg := 0.U
    emitIndexReg := 0.U
    when(cfgInvalid) {
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      symbolCountReg := io.cfg.bits.symbolCount
      stateReg := sClear
    }
  }

  when(stateReg === sClear) {
    symbolReg(clearIndexReg) := 0.U
    frequencyReg(clearIndexReg) := 0.U
    when(clearIndexReg === (maxEntries - 1).U) {
      clearIndexReg := 0.U
      stateReg := sAccept
    }.otherwise {
      clearIndexReg := clearIndexReg + 1.U
    }
  }

  val seenNext = seenReg + 1.U
  val markerMalformed =
    io.in.bits.frameStart =/= (seenReg === 0.U) ||
      io.in.bits.frameEnd =/= (seenNext === symbolCountReg)

  when(io.in.fire) {
    when(markerMalformed) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      pendingSymbolReg := io.in.bits.symbol
      pendingLastReg := seenNext === symbolCountReg
      pendingIndexReg := 0.U
      scanIndexReg := 0.U
      seenReg := seenNext
      when(entryCountReg === 0.U) {
        stateReg := sWriteInsert
      }.otherwise {
        stateReg := sScanLoad
      }
    }
  }

  // Register the indexed symbol read before compare/control. This preserves
  // the selected 128-entry timing architecture instead of recreating a wide
  // index-to-compare-to-enable combinational path.
  when(stateReg === sScanLoad) {
    scanSymbolReg := symbolReg(scanIndexReg)
    scanLastReg := scanIndexReg +& 1.U === entryCountReg
    stateReg := sScanCheck
  }

  when(stateReg === sScanCheck) {
    val scanMatches = scanSymbolReg === pendingSymbolReg
    val insertBefore = pendingSymbolReg < scanSymbolReg
    val dictionaryFull = entryCountReg === maxEntries.U

    when(scanMatches) {
      pendingIndexReg := scanIndexReg
      stateReg := sWriteMatch
    }.elsewhen(insertBefore) {
      when(dictionaryFull) {
        abort(StreamStatus.CapacityExceeded)
      }.otherwise {
        pendingIndexReg := scanIndexReg
        shiftSourceIndexReg :=
          (entryCountReg - 1.U)(EntryIndexBits - 1, 0)
        stateReg := sShift
      }
    }.elsewhen(scanLastReg) {
      when(dictionaryFull) {
        abort(StreamStatus.CapacityExceeded)
      }.otherwise {
        pendingIndexReg := entryCountReg(EntryIndexBits - 1, 0)
        stateReg := sWriteInsert
      }
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
      stateReg := sScanLoad
    }
  }

  when(stateReg === sShift) {
    val shiftDestination = shiftSourceIndexReg +& 1.U
    symbolReg(shiftDestination(EntryIndexBits - 1, 0)) :=
      symbolReg(shiftSourceIndexReg)
    frequencyReg(shiftDestination(EntryIndexBits - 1, 0)) :=
      frequencyReg(shiftSourceIndexReg)
    when(shiftSourceIndexReg === pendingIndexReg) {
      stateReg := sWriteInsert
    }.otherwise {
      shiftSourceIndexReg := shiftSourceIndexReg - 1.U
    }
  }

  when(stateReg === sWriteMatch) {
    frequencyReg(pendingIndexReg) :=
      frequencyReg(pendingIndexReg) + 1.U
    finishPending()
  }

  when(stateReg === sWriteInsert) {
    symbolReg(pendingIndexReg) := pendingSymbolReg
    frequencyReg(pendingIndexReg) := 1.U
    entryCountReg := entryCountReg + 1.U
    finishPending()
  }

  when(io.summary.fire) {
    emitIndexReg := 0.U
    stateReg := sEmitEntries
  }

  when(io.out.fire) {
    when(io.out.bits.frameEnd) {
      emitIndexReg := 0.U
      stateReg := sIdle
    }.otherwise {
      emitIndexReg := emitIndexReg + 1.U
    }
  }
}

/**
  * Complete reusable symbol-frame to addressed sparse-Huffman artifact path.
  *
  * A narrow build command and entropy-symbol stream feed the streamed
  * histogram. Its summary derives the exact tree bounds required by
  * SparseHuffmanArtifactProducedStore, while ordered frequency beats pass
  * through an elastic register. Family metadata remains uninterpreted.
  */
class SparseHuffmanSymbolStreamArtifactStore(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16,
    val useExplicitBlockRam: Boolean = false
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSymbols)
  require(maxCodeBits >= 1)
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  private val EntryAddressBits = math.max(1, log2Ceil(maxCodeEntries))
  private val NodeAddressBits =
    math.max(1, log2Ceil(2 * maxCodeEntries - 1))
  private val NodeCountBits =
    math.max(1, log2Ceil(2 * maxCodeEntries))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseHuffmanArtifactBuildConfig(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))

    val descriptor = Decoupled(new SparseHuffmanArtifactDescriptor(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    ))
    val histogramRead = Flipped(Decoupled(UInt(EntryAddressBits.W)))
    val histogramOut = Decoupled(new SparseSymbolFrequencyBeat(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))
    val codebookRead = Flipped(Decoupled(UInt(EntryAddressBits.W)))
    val codebookOut = Decoupled(new HuffmanCodebookEntryBeat(
      symbolBits, maxCodeEntries, maxCodeBits
    ))
    val treeRead = Flipped(Decoupled(UInt(NodeAddressBits.W)))
    val treeOut = Decoupled(new HuffmanTreeNodeBeat(
      symbolBits, maxCodeEntries
    ))
    val release = Flipped(Decoupled(UInt(frameIdBits.W)))

    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val histogram = Module(new BoundedSparseSymbolHistogramStreamed(
    symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits
  ))
  private val artifactStore = Module(new SparseHuffmanArtifactProducedStore(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    metadataBits,
    frameIdBits,
    useExplicitBlockRam
  ))

  val metadataReg = RegInit(0.U(metadataBits.W))

  histogram.io.cfg.valid :=
    io.cfg.valid && artifactStore.io.cfg.ready
  histogram.io.cfg.bits.frameId := io.cfg.bits.frameId
  histogram.io.cfg.bits.symbolCount := io.cfg.bits.symbolCount
  io.cfg.ready :=
    histogram.io.cfg.ready && artifactStore.io.cfg.ready
  when(io.cfg.fire) {
    metadataReg := io.cfg.bits.metadata
  }
  histogram.io.in <> io.in

  // Non-flowing one-entry links isolate the histogram emit counters from the
  // tree builder's validation state and preserve each boundary under stalls.
  val summaryLink = Queue(
    histogram.io.summary, entries = 1, pipe = false, flow = false
  )
  val histogramLink = Queue(
    histogram.io.out, entries = 1, pipe = false, flow = false
  )

  val nodeCount = Wire(UInt(NodeCountBits.W))
  nodeCount := (summaryLink.bits.entryCount << 1) - 1.U

  artifactStore.io.cfg.valid := summaryLink.valid
  artifactStore.io.cfg.bits.frameId := summaryLink.bits.frameId
  artifactStore.io.cfg.bits.symbolCount := summaryLink.bits.symbolCount
  artifactStore.io.cfg.bits.entryCount := summaryLink.bits.entryCount
  artifactStore.io.cfg.bits.symbolOffset := summaryLink.bits.symbolOffset
  artifactStore.io.cfg.bits.stateNum := summaryLink.bits.stateNum
  artifactStore.io.cfg.bits.nodeCount := nodeCount
  artifactStore.io.cfg.bits.rootIndex := nodeCount - 1.U
  artifactStore.io.cfg.bits.metadata := metadataReg
  summaryLink.ready := artifactStore.io.cfg.ready

  artifactStore.io.histogramIn <> histogramLink

  io.descriptor <> artifactStore.io.descriptor
  artifactStore.io.histogramRead <> io.histogramRead
  io.histogramOut <> artifactStore.io.histogramOut
  artifactStore.io.codebookRead <> io.codebookRead
  io.codebookOut <> artifactStore.io.codebookOut
  artifactStore.io.treeRead <> io.treeRead
  io.treeOut <> artifactStore.io.treeOut
  artifactStore.io.release <> io.release

  io.error.valid :=
    histogram.io.error.valid || artifactStore.io.error.valid
  io.error.bits := Mux(
    histogram.io.error.valid,
    histogram.io.error.bits,
    artifactStore.io.error.bits
  )
  io.busy := histogram.io.busy || artifactStore.io.busy
}

/** Production-depth standalone histogram characterization target. */
object EmitBoundedSparseSymbolHistogramStreamed4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedSparseSymbolHistogramStreamed(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxEntries = 128
    ),
    Array(
      "--target-dir",
      "build/bounded_sparse_symbol_histogram_streamed_4096x128"
    )
  )
}

/** Production-depth connected symbol-to-artifact characterization target. */
object EmitSparseHuffmanSymbolStreamArtifactStore4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanSymbolStreamArtifactStore(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/sparse_huffman_symbol_stream_artifact_store_4096x128"
    )
  )
}
