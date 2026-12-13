/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramStreamedBlockRam,
 *   SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram
 *
 * - Inputs: cfg (SparseSymbolHistogramConfig), in (EntropySymbolBeat).
 * - Outputs: summary, out, error, busy.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * BRAM-backed physical implementation of the sorted streamed histogram.
  *
  * Its semantic contract matches [[BoundedSparseSymbolHistogramStreamed]]. One
  * packed symbol/frequency entry is read, registered, compared, and updated at
  * a time. Insert shifts are likewise read/capture/write sequences. This adds
  * bounded scan cycles but removes the 128-way dynamic register write network
  * whose routing dominated the connected PEH1 artifact scheduler.
  */
class BoundedSparseSymbolHistogramStreamedBlockRam(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1 && symbolBits <= Int.MaxValue - 1)
  require(
    maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1
  )
  require(maxEntries >= 2 && maxEntries <= maxFrameSymbols)
  require((BigInt(maxEntries) - 1).bitLength <= symbolBits)
  require(frameIdBits >= 1)

  private val SymbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val EntryCountBits = log2Ceil(maxEntries + 1)
  private val EntryIndexBits = math.max(1, log2Ceil(maxEntries))
  require(BigInt(symbolBits) + SymbolCountBits <= Int.MaxValue)
  private val WordBits = symbolBits + SymbolCountBits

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

  private val memory = Module(new ExplicitBlockRam1R1W(
    maxEntries, WordBits
  ))
  memory.io.clock := clock
  private val readEnable = WireDefault(false.B)
  private val readAddress = WireDefault(0.U(EntryIndexBits.W))
  private val writeEnable = WireDefault(false.B)
  private val writeAddress = WireDefault(0.U(EntryIndexBits.W))
  private val writeData = WireDefault(0.U(WordBits.W))
  memory.io.readEnable := readEnable
  memory.io.readAddress := readAddress
  memory.io.writeEnable := writeEnable
  memory.io.writeAddress := writeAddress
  memory.io.writeData := writeData

  private def wordSymbol(word: UInt): UInt =
    word(WordBits - 1, SymbolCountBits)
  private def wordFrequency(word: UInt): UInt =
    word(SymbolCountBits - 1, 0)

  private val Seq(
    sIdle,
    sClear,
    sAccept,
    sScanIssue,
    sScanCapture,
    sScanCheck,
    sShiftIssue,
    sShiftCapture,
    sShiftWrite,
    sWriteMatch,
    sWriteInsert,
    sSummaryFirstIssue,
    sSummaryFirstCapture,
    sSummaryLastIssue,
    sSummaryLastCapture,
    sEmitSummary,
    sEmitIssue,
    sEmitCapture,
    sEmitOutput
  ) = Enum(19)
  private val stateReg = RegInit(sIdle)

  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val symbolCountReg = Reg(UInt(SymbolCountBits.W))
  private val seenReg = RegInit(0.U(SymbolCountBits.W))
  private val entryCountReg = RegInit(0.U(EntryCountBits.W))
  private val clearIndexReg = RegInit(0.U(EntryIndexBits.W))
  private val scanIndexReg = RegInit(0.U(EntryIndexBits.W))
  private val shiftSourceIndexReg = RegInit(0.U(EntryIndexBits.W))
  private val pendingIndexReg = RegInit(0.U(EntryIndexBits.W))
  private val pendingSymbolReg = RegInit(0.U(symbolBits.W))
  private val pendingLastReg = RegInit(false.B)
  private val scanWordReg = Reg(UInt(WordBits.W))
  private val shiftWordReg = Reg(UInt(WordBits.W))
  private val firstSymbolReg = Reg(UInt(symbolBits.W))
  private val finalSymbolReg = Reg(UInt(symbolBits.W))
  private val emitIndexReg = RegInit(0.U(EntryIndexBits.W))
  private val emitWordReg = Reg(UInt(WordBits.W))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  private val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U
  private val finalEntryIndex =
    (entryCountReg - 1.U)(EntryIndexBits - 1, 0)

  io.cfg.ready := stateReg === sIdle
  io.in.ready := stateReg === sAccept
  io.summary.valid := stateReg === sEmitSummary
  io.summary.bits.frameId := frameIdReg
  io.summary.bits.symbolCount := symbolCountReg
  io.summary.bits.entryCount := entryCountReg
  io.summary.bits.symbolOffset := firstSymbolReg
  io.summary.bits.stateNum :=
    Cat(0.U(1.W), finalSymbolReg) -
      Cat(0.U(1.W), firstSymbolReg) + 2.U
  io.out.valid := stateReg === sEmitOutput
  io.out.bits.index := emitIndexReg
  io.out.bits.entry.symbol := wordSymbol(emitWordReg)
  io.out.bits.entry.frequency := wordFrequency(emitWordReg)
  io.out.bits.frameStart := emitIndexReg === 0.U
  io.out.bits.frameEnd := emitIndexReg === finalEntryIndex
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= sIdle
  errorValidReg := false.B

  private def abort(status: StreamStatus.Type): Unit = {
    stateReg := sIdle
    seenReg := 0.U
    entryCountReg := 0.U
    emitIndexReg := 0.U
    errorValidReg := true.B
    errorStatusReg := status
  }

  private def finishPending(): Unit = {
    when(pendingLastReg) {
      stateReg := sSummaryFirstIssue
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
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      symbolCountReg := io.cfg.bits.symbolCount
      stateReg := sClear
    }
  }

  when(stateReg === sClear) {
    writeEnable := true.B
    writeAddress := clearIndexReg
    writeData := 0.U
    when(clearIndexReg === (maxEntries - 1).U) {
      clearIndexReg := 0.U
      stateReg := sAccept
    }.otherwise {
      clearIndexReg := clearIndexReg + 1.U
    }
  }

  private val seenNext = seenReg + 1.U
  private val markerMalformed =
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
        stateReg := sScanIssue
      }
    }
  }

  when(stateReg === sScanIssue) {
    readEnable := true.B
    readAddress := scanIndexReg
    stateReg := sScanCapture
  }
  when(stateReg === sScanCapture) {
    scanWordReg := memory.io.readData
    stateReg := sScanCheck
  }
  when(stateReg === sScanCheck) {
    val symbol = wordSymbol(scanWordReg)
    val scanMatches = symbol === pendingSymbolReg
    val insertBefore = pendingSymbolReg < symbol
    val scanLast = scanIndexReg +& 1.U === entryCountReg
    val dictionaryFull = entryCountReg === maxEntries.U
    when(scanMatches) {
      pendingIndexReg := scanIndexReg
      stateReg := sWriteMatch
    }.elsewhen(insertBefore) {
      when(dictionaryFull) {
        abort(StreamStatus.CapacityExceeded)
      }.otherwise {
        pendingIndexReg := scanIndexReg
        shiftSourceIndexReg := finalEntryIndex
        stateReg := sShiftIssue
      }
    }.elsewhen(scanLast) {
      when(dictionaryFull) {
        abort(StreamStatus.CapacityExceeded)
      }.otherwise {
        pendingIndexReg := entryCountReg(EntryIndexBits - 1, 0)
        stateReg := sWriteInsert
      }
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
      stateReg := sScanIssue
    }
  }

  when(stateReg === sShiftIssue) {
    readEnable := true.B
    readAddress := shiftSourceIndexReg
    stateReg := sShiftCapture
  }
  when(stateReg === sShiftCapture) {
    shiftWordReg := memory.io.readData
    stateReg := sShiftWrite
  }
  when(stateReg === sShiftWrite) {
    writeEnable := true.B
    writeAddress := shiftSourceIndexReg + 1.U
    writeData := shiftWordReg
    when(shiftSourceIndexReg === pendingIndexReg) {
      stateReg := sWriteInsert
    }.otherwise {
      shiftSourceIndexReg := shiftSourceIndexReg - 1.U
      stateReg := sShiftIssue
    }
  }

  when(stateReg === sWriteMatch) {
    writeEnable := true.B
    writeAddress := pendingIndexReg
    val incrementedFrequency = wordFrequency(scanWordReg) + 1.U
    writeData := Cat(
      wordSymbol(scanWordReg),
      incrementedFrequency(SymbolCountBits - 1, 0)
    )
    finishPending()
  }
  when(stateReg === sWriteInsert) {
    writeEnable := true.B
    writeAddress := pendingIndexReg
    writeData := Cat(pendingSymbolReg, 1.U(SymbolCountBits.W))
    entryCountReg := entryCountReg + 1.U
    finishPending()
  }

  when(stateReg === sSummaryFirstIssue) {
    readEnable := true.B
    readAddress := 0.U
    stateReg := sSummaryFirstCapture
  }
  when(stateReg === sSummaryFirstCapture) {
    firstSymbolReg := wordSymbol(memory.io.readData)
    stateReg := sSummaryLastIssue
  }
  when(stateReg === sSummaryLastIssue) {
    readEnable := true.B
    readAddress := finalEntryIndex
    stateReg := sSummaryLastCapture
  }
  when(stateReg === sSummaryLastCapture) {
    finalSymbolReg := wordSymbol(memory.io.readData)
    stateReg := sEmitSummary
  }
  when(io.summary.fire) {
    emitIndexReg := 0.U
    stateReg := sEmitIssue
  }

  when(stateReg === sEmitIssue) {
    readEnable := true.B
    readAddress := emitIndexReg
    stateReg := sEmitCapture
  }
  when(stateReg === sEmitCapture) {
    emitWordReg := memory.io.readData
    stateReg := sEmitOutput
  }
  when(io.out.fire) {
    when(io.out.bits.frameEnd) {
      emitIndexReg := 0.U
      stateReg := sIdle
    }.otherwise {
      emitIndexReg := emitIndexReg + 1.U
      stateReg := sEmitIssue
    }
  }
}

/**
  * Symbol-to-artifact composition using the BRAM-backed histogram candidate.
  */
class SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16,
    val useExplicitBlockRam: Boolean = true,
    val registerCodebookWrites: Boolean = false,
    val deriveMetadataFromZeroSymbol: Boolean = false,
    val useDenseCounterHistogram: Boolean = false
) extends Module {
  require(symbolBits >= 1 && symbolBits <= Int.MaxValue - 1)
  require(
    maxFrameSymbols >= 2 && maxFrameSymbols <= Int.MaxValue - 1
  )
  require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSymbols)
  require(maxCodeEntries <= Int.MaxValue / 2)
  require((BigInt(maxCodeEntries) - 1).bitLength <= symbolBits)
  require(maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1)
  require(metadataBits >= 1)
  require(frameIdBits >= 1)
  require(
    !deriveMetadataFromZeroSymbol ||
      BigInt(maxFrameSymbols).bitLength <= metadataBits
  )
  require(
    !useDenseCounterHistogram ||
      ((maxCodeEntries & (maxCodeEntries - 1)) == 0 &&
        Integer.numberOfTrailingZeros(maxCodeEntries) == symbolBits)
  )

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

  private val artifactStore = Module(new SparseHuffmanArtifactProducedStore(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    metadataBits,
    frameIdBits,
    useExplicitBlockRam,
    registerCodebookWrites
  ))
  private val metadataReg = RegInit(0.U(metadataBits.W))
  private val histogramSummary = Wire(Decoupled(
    new SparseSymbolHistogramSummary(
      symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits
    )
  ))
  private val histogramEntries = Wire(Decoupled(
    new SparseSymbolFrequencyBeat(
      symbolBits, maxFrameSymbols, maxCodeEntries
    )
  ))
  private val histogramErrorValid = Wire(Bool())
  private val histogramErrorBits = Wire(StreamStatus())
  private val histogramBusy = Wire(Bool())

  if (useDenseCounterHistogram) {
    val histogram = Module(new DenseAlphabetHistogramStreamed(
      symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits
    ))
    histogram.io.cfg.valid := io.cfg.valid && artifactStore.io.cfg.ready
    histogram.io.cfg.bits.frameId := io.cfg.bits.frameId
    histogram.io.cfg.bits.symbolCount := io.cfg.bits.symbolCount
    io.cfg.ready := histogram.io.cfg.ready && artifactStore.io.cfg.ready
    histogram.io.in.valid := io.in.valid
    histogram.io.in.bits := io.in.bits
    io.in.ready := histogram.io.in.ready
    histogramSummary.valid := histogram.io.summary.valid
    histogramSummary.bits := histogram.io.summary.bits
    histogram.io.summary.ready := histogramSummary.ready
    histogramEntries.valid := histogram.io.out.valid
    histogramEntries.bits := histogram.io.out.bits
    histogram.io.out.ready := histogramEntries.ready
    histogramErrorValid := histogram.io.error.valid
    histogramErrorBits := histogram.io.error.bits
    histogramBusy := histogram.io.busy
  } else {
    val histogram = Module(
      new BoundedSparseSymbolHistogramStreamedBlockRam(
        symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits
      )
    )
    histogram.io.cfg.valid := io.cfg.valid && artifactStore.io.cfg.ready
    histogram.io.cfg.bits.frameId := io.cfg.bits.frameId
    histogram.io.cfg.bits.symbolCount := io.cfg.bits.symbolCount
    io.cfg.ready := histogram.io.cfg.ready && artifactStore.io.cfg.ready
    histogram.io.in.valid := io.in.valid
    histogram.io.in.bits := io.in.bits
    io.in.ready := histogram.io.in.ready
    histogramSummary.valid := histogram.io.summary.valid
    histogramSummary.bits := histogram.io.summary.bits
    histogram.io.summary.ready := histogramSummary.ready
    histogramEntries.valid := histogram.io.out.valid
    histogramEntries.bits := histogram.io.out.bits
    histogram.io.out.ready := histogramEntries.ready
    histogramErrorValid := histogram.io.error.valid
    histogramErrorBits := histogram.io.error.bits
    histogramBusy := histogram.io.busy
  }
  when(io.cfg.fire) {
    metadataReg := Mux(
      deriveMetadataFromZeroSymbol.B,
      0.U,
      io.cfg.bits.metadata
    )
  }
  if (deriveMetadataFromZeroSymbol) {
    when(io.in.fire && io.in.bits.symbol === 0.U) {
      metadataReg := metadataReg + 1.U
    }
  }

  private val summaryLink = Queue(
    histogramSummary, entries = 1, pipe = false, flow = false
  )
  private val histogramLink = Queue(
    histogramEntries, entries = 1, pipe = false, flow = false
  )
  private val nodeCount = Wire(UInt(NodeCountBits.W))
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
  io.error.valid := histogramErrorValid || artifactStore.io.error.valid
  io.error.bits := Mux(
    histogramErrorValid,
    histogramErrorBits,
    artifactStore.io.error.bits
  )
  io.busy := histogramBusy || artifactStore.io.busy
}

object EmitBoundedSparseSymbolHistogramStreamedBlockRam4096x128
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedSparseSymbolHistogramStreamedBlockRam(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxEntries = 128
    ),
    Array(
      "--target-dir",
      "build/bounded_sparse_symbol_histogram_streamed_bram_4096x128"
    )
  )
}

object EmitSparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram4096x128
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/sparse_huffman_symbol_stream_artifact_store_bram_4096x128"
    )
  )
}
