/*
 * ReMoZ | storage | SparseHuffmanArtifactProducedStore,
 *   SparseHuffmanArtifactProducerStreamed
 *
 * - Inputs: cfg (SparseHuffmanArtifactStoreConfig), histogramIn
 *   (SparseSymbolFrequencyBeat).
 * - Outputs: storeCfg, histogramOut, treeOut, codebookOut, error, busy.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._
import modularhwcomp.storage.SparseHuffmanArtifactStoreAddressed

/**
  * Builds canonical sparse-Huffman tree and codebook streams from a validated
  * ordered histogram stream.
  *
  * The producer never exposes a frame-wide histogram, tree, or codebook
  * transaction. It retains only indexed construction state, performs the same
  * stable (frequency, creation-index) iterative merge as the reference builder,
  * preflights every leaf depth, and then publishes one store configuration
  * followed by narrow histogram, creation-order tree, and codebook streams.
  *
  * Depth preflight occurs before the store configuration is published. Thus a
  * code-width failure cannot leave an attached store holding a partial frame.
  * The deliberate tradeoff is a second leaf walk when codes are emitted; this
  * reduces retained codebook state and keeps failure atomic.
  */
class SparseHuffmanArtifactProducerStreamed(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1 && symbolBits <= Int.MaxValue - 1)
  require(
    maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1
  )
  require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSymbols)
  require(maxCodeEntries <= Int.MaxValue / 2)
  require((BigInt(maxCodeEntries) - 1).bitLength <= symbolBits)
  require(maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1)
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  private val MaxNodes = 2 * maxCodeEntries - 1
  private val SymbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val EntryCountBits = log2Ceil(maxCodeEntries + 1)
  private val EntryIndexBits = math.max(1, log2Ceil(maxCodeEntries))
  private val NodeCountBits = log2Ceil(MaxNodes + 1)
  private val NodeIndexBits = math.max(1, log2Ceil(MaxNodes))
  private val CodeLengthBits = log2Ceil(maxCodeBits + 1)
  private val HistogramSumBits = SymbolCountBits + 1

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseHuffmanArtifactStoreConfig(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    )))
    val histogramIn = Flipped(Decoupled(new SparseSymbolFrequencyBeat(
      symbolBits, maxFrameSymbols, maxCodeEntries
    )))

    val storeCfg = Decoupled(new SparseHuffmanArtifactStoreConfig(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    ))
    val histogramOut = Decoupled(new SparseSymbolFrequencyBeat(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))
    val treeOut = Decoupled(new HuffmanTreeNodeBeat(
      symbolBits, maxCodeEntries
    ))
    val codebookOut = Decoupled(new HuffmanCodebookEntryBeat(
      symbolBits, maxCodeEntries, maxCodeBits
    ))

    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val Seq(
    sIdle,
    sClear,
    sLoadHistogram,
    sScanRead,
    sScanCompare,
    sMerge,
    sDepthStart,
    sDepthWalk,
    sPublishCfg,
    sEmitHistogram,
    sEmitTree,
    sCodeStart,
    sCodeWalk,
    sEmitCode
  ) = Enum(14)
  private val stateReg = RegInit(sIdle)

  private val cfgReg = Reg(new SparseHuffmanArtifactStoreConfig(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    metadataBits,
    frameIdBits
  ))

  private val nodeFrequencyReg =
    Reg(Vec(MaxNodes, UInt(SymbolCountBits.W)))
  private val nodeLiveReg =
    RegInit(VecInit(Seq.fill(MaxNodes)(false.B)))
  private val nodeSymbolReg =
    Reg(Vec(maxCodeEntries, UInt(symbolBits.W)))
  private val leftIndexReg =
    Reg(Vec(MaxNodes, UInt(NodeIndexBits.W)))
  private val rightIndexReg =
    Reg(Vec(MaxNodes, UInt(NodeIndexBits.W)))
  private val parentIndexReg =
    Reg(Vec(MaxNodes, UInt(NodeIndexBits.W)))
  private val parentIsRightReg =
    RegInit(VecInit(Seq.fill(MaxNodes)(false.B)))

  private val clearIndexReg = RegInit(0.U(NodeIndexBits.W))
  private val histogramCountReg = RegInit(0.U(EntryCountBits.W))
  private val histogramTotalReg = RegInit(0.U(HistogramSumBits.W))
  private val previousSymbolReg = Reg(UInt(symbolBits.W))

  private val scanNodeReg = RegInit(0.U(NodeIndexBits.W))
  private val nextNodeReg = RegInit(0.U(NodeCountBits.W))
  private val activeNodeCountReg = RegInit(0.U(EntryCountBits.W))
  private val firstValidReg = RegInit(false.B)
  private val firstFrequencyReg = RegInit(0.U(SymbolCountBits.W))
  private val firstIndexReg = RegInit(0.U(NodeIndexBits.W))
  private val secondValidReg = RegInit(false.B)
  private val secondFrequencyReg = RegInit(0.U(SymbolCountBits.W))
  private val secondIndexReg = RegInit(0.U(NodeIndexBits.W))

  private val candidateValidReg = RegInit(false.B)
  private val candidateFrequencyReg = RegInit(0.U(SymbolCountBits.W))
  private val candidateIndexReg = RegInit(0.U(NodeIndexBits.W))
  private val candidateLastReg = RegInit(false.B)

  private val depthLeafReg = RegInit(0.U(EntryIndexBits.W))
  private val codeLeafReg = RegInit(0.U(EntryIndexBits.W))
  private val walkNodeReg = RegInit(0.U(NodeIndexBits.W))
  private val walkLengthReg = RegInit(0.U(CodeLengthBits.W))
  private val walkCodeReg = RegInit(0.U(maxCodeBits.W))
  private val emitIndexReg = RegInit(0.U(NodeIndexBits.W))

  private val errorValidReg = RegInit(false.B)
  private val errorBitsReg = RegInit(StreamStatus.InternalError)

  private val maxStateNum =
    Cat(1.U(1.W), 1.U(symbolBits.W))
  private val expectedNodeCount =
    (io.cfg.bits.entryCount << 1) - 1.U
  private val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U ||
      io.cfg.bits.entryCount === 0.U ||
      io.cfg.bits.entryCount > maxCodeEntries.U ||
      io.cfg.bits.entryCount > io.cfg.bits.symbolCount ||
      io.cfg.bits.nodeCount =/= expectedNodeCount ||
      io.cfg.bits.rootIndex.pad(NodeCountBits) + 1.U =/=
        io.cfg.bits.nodeCount ||
      io.cfg.bits.stateNum === 0.U ||
      io.cfg.bits.stateNum > maxStateNum

  io.cfg.ready := stateReg === sIdle
  io.histogramIn.ready := stateReg === sLoadHistogram

  io.storeCfg.valid := stateReg === sPublishCfg
  io.storeCfg.bits := cfgReg

  io.histogramOut.valid := stateReg === sEmitHistogram
  io.histogramOut.bits.index :=
    emitIndexReg(EntryIndexBits - 1, 0)
  io.histogramOut.bits.entry.symbol :=
    nodeSymbolReg(emitIndexReg(EntryIndexBits - 1, 0))
  io.histogramOut.bits.entry.frequency :=
    nodeFrequencyReg(emitIndexReg)
  io.histogramOut.bits.frameStart := emitIndexReg === 0.U
  io.histogramOut.bits.frameEnd :=
    emitIndexReg.pad(EntryCountBits) + 1.U === cfgReg.entryCount

  private val emittingLeaf =
    emitIndexReg.pad(NodeCountBits) < cfgReg.entryCount
  io.treeOut.valid := stateReg === sEmitTree
  io.treeOut.bits.index := emitIndexReg
  io.treeOut.bits.node.terminal := emittingLeaf
  io.treeOut.bits.node.symbol := Mux(
    emittingLeaf,
    nodeSymbolReg(emitIndexReg(EntryIndexBits - 1, 0)),
    0.U
  )
  io.treeOut.bits.node.leftValid := !emittingLeaf
  io.treeOut.bits.node.leftIndex := Mux(
    emittingLeaf, 0.U, leftIndexReg(emitIndexReg)
  )
  io.treeOut.bits.node.rightValid := !emittingLeaf
  io.treeOut.bits.node.rightIndex := Mux(
    emittingLeaf, 0.U, rightIndexReg(emitIndexReg)
  )
  io.treeOut.bits.frameStart := emitIndexReg === 0.U
  io.treeOut.bits.frameEnd :=
    emitIndexReg.pad(NodeCountBits) + 1.U === cfgReg.nodeCount

  private val oneSymbol = cfgReg.entryCount === 1.U
  io.codebookOut.valid := stateReg === sEmitCode
  io.codebookOut.bits.index := codeLeafReg
  io.codebookOut.bits.entry.symbol := nodeSymbolReg(codeLeafReg)
  io.codebookOut.bits.entry.code :=
    Mux(oneSymbol, 0.U, walkCodeReg)
  io.codebookOut.bits.entry.bitLength :=
    Mux(oneSymbol, 1.U, walkLengthReg)
  io.codebookOut.bits.frameStart := codeLeafReg === 0.U
  io.codebookOut.bits.frameEnd :=
    codeLeafReg +& 1.U === cfgReg.entryCount

  io.error.valid := errorValidReg
  io.error.bits := errorBitsReg
  io.busy := stateReg =/= sIdle

  errorValidReg := false.B

  private def abort(status: StreamStatus.Type): Unit = {
    stateReg := sIdle
    errorValidReg := true.B
    errorBitsReg := status
  }

  when(io.cfg.fire) {
    when(cfgInvalid) {
      abort(StreamStatus.UnsupportedConfig)
    }.otherwise {
      cfgReg := io.cfg.bits
      clearIndexReg := 0.U
      histogramCountReg := 0.U
      histogramTotalReg := 0.U
      stateReg := sClear
    }
  }

  // Clear one construction slot per cycle rather than driving every node from
  // the frame command. This keeps reset/control fanout independent of capacity.
  when(stateReg === sClear) {
    nodeFrequencyReg(clearIndexReg) := 0.U
    nodeLiveReg(clearIndexReg) := false.B
    leftIndexReg(clearIndexReg) := 0.U
    rightIndexReg(clearIndexReg) := 0.U
    parentIndexReg(clearIndexReg) := 0.U
    parentIsRightReg(clearIndexReg) := false.B
    when(clearIndexReg < maxCodeEntries.U) {
      nodeSymbolReg(clearIndexReg(EntryIndexBits - 1, 0)) := 0.U
    }
    when(clearIndexReg === (MaxNodes - 1).U) {
      stateReg := sLoadHistogram
    }.otherwise {
      clearIndexReg := clearIndexReg + 1.U
    }
  }

  private val histogramCountNext = histogramCountReg + 1.U
  private val histogramTotalNext =
    histogramTotalReg +& io.histogramIn.bits.entry.frequency
  private val histogramExpectedStart = histogramCountReg === 0.U
  private val histogramExpectedEnd =
    histogramCountNext === cfgReg.entryCount
  private val histogramExpectedStateNum =
    Cat(0.U(1.W), io.histogramIn.bits.entry.symbol) -
      Cat(0.U(1.W), cfgReg.symbolOffset) + 2.U
  private val histogramInvalid =
    io.histogramIn.bits.index =/=
      histogramCountReg(EntryIndexBits - 1, 0) ||
      io.histogramIn.bits.frameStart =/= histogramExpectedStart ||
      io.histogramIn.bits.frameEnd =/= histogramExpectedEnd ||
      io.histogramIn.bits.entry.frequency === 0.U ||
      histogramTotalNext >
        cfgReg.symbolCount.pad(HistogramSumBits + 1) ||
      (histogramCountReg === 0.U &&
        io.histogramIn.bits.entry.symbol =/= cfgReg.symbolOffset) ||
      (histogramCountReg =/= 0.U &&
        io.histogramIn.bits.entry.symbol <= previousSymbolReg) ||
      (histogramExpectedEnd &&
        histogramTotalNext =/=
          cfgReg.symbolCount.pad(HistogramSumBits + 1)) ||
      (histogramExpectedEnd &&
        histogramExpectedStateNum =/= cfgReg.stateNum)

  when(io.histogramIn.fire) {
    when(histogramInvalid) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      val index = histogramCountReg(EntryIndexBits - 1, 0)
      nodeSymbolReg(index) := io.histogramIn.bits.entry.symbol
      nodeFrequencyReg(index) := io.histogramIn.bits.entry.frequency
      nodeLiveReg(index) := true.B
      histogramCountReg := histogramCountNext
      histogramTotalReg :=
        histogramTotalNext(HistogramSumBits - 1, 0)
      previousSymbolReg := io.histogramIn.bits.entry.symbol

      when(histogramExpectedEnd) {
        nextNodeReg := cfgReg.entryCount
        activeNodeCountReg := cfgReg.entryCount
        when(cfgReg.entryCount === 1.U) {
          depthLeafReg := 0.U
          stateReg := sDepthStart
        }.otherwise {
          scanNodeReg := 0.U
          firstValidReg := false.B
          secondValidReg := false.B
          stateReg := sScanRead
        }
      }
    }
  }

  // Stable ordering is frequency first and creation index second, matching the
  // frame-wide semantic oracle exactly.
  // Register the indexed node read before comparing it with the two minima.
  // This costs one extra cycle per scanned node but isolates the capacity-wide
  // register mux from the stable-order comparison and selection network.
  when(stateReg === sScanRead) {
    candidateValidReg := nodeLiveReg(scanNodeReg)
    candidateFrequencyReg := nodeFrequencyReg(scanNodeReg)
    candidateIndexReg := scanNodeReg
    candidateLastReg :=
      scanNodeReg === (nextNodeReg - 1.U)(NodeIndexBits - 1, 0)
    stateReg := sScanCompare
  }

  when(stateReg === sScanCompare) {
    val beforeFirst =
      candidateValidReg &&
        (!firstValidReg ||
          candidateFrequencyReg < firstFrequencyReg ||
          (candidateFrequencyReg === firstFrequencyReg &&
            candidateIndexReg < firstIndexReg))
    val beforeSecond =
      candidateValidReg && !beforeFirst &&
        (!secondValidReg ||
          candidateFrequencyReg < secondFrequencyReg ||
          (candidateFrequencyReg === secondFrequencyReg &&
            candidateIndexReg < secondIndexReg))

    when(beforeFirst) {
      secondValidReg := firstValidReg
      secondFrequencyReg := firstFrequencyReg
      secondIndexReg := firstIndexReg
      firstValidReg := true.B
      firstFrequencyReg := candidateFrequencyReg
      firstIndexReg := candidateIndexReg
    }.elsewhen(beforeSecond) {
      secondValidReg := true.B
      secondFrequencyReg := candidateFrequencyReg
      secondIndexReg := candidateIndexReg
    }

    when(candidateLastReg) {
      stateReg := sMerge
    }.otherwise {
      scanNodeReg := candidateIndexReg + 1.U
      stateReg := sScanRead
    }
  }

  when(stateReg === sMerge) {
    assert(firstValidReg && secondValidReg)
    val parentIndex = nextNodeReg(NodeIndexBits - 1, 0)
    val parentFrequency = firstFrequencyReg + secondFrequencyReg

    assert(parentFrequency <= maxFrameSymbols.U)
    nodeLiveReg(firstIndexReg) := false.B
    nodeLiveReg(secondIndexReg) := false.B
    nodeFrequencyReg(parentIndex) := parentFrequency
    nodeLiveReg(parentIndex) := true.B
    leftIndexReg(parentIndex) := firstIndexReg
    rightIndexReg(parentIndex) := secondIndexReg
    parentIndexReg(firstIndexReg) := parentIndex
    parentIsRightReg(firstIndexReg) := false.B
    parentIndexReg(secondIndexReg) := parentIndex
    parentIsRightReg(secondIndexReg) := true.B
    nextNodeReg := nextNodeReg + 1.U
    activeNodeCountReg := activeNodeCountReg - 1.U

    when(activeNodeCountReg === 2.U) {
      depthLeafReg := 0.U
      stateReg := sDepthStart
    }.otherwise {
      scanNodeReg := 0.U
      firstValidReg := false.B
      secondValidReg := false.B
      stateReg := sScanRead
    }
  }

  // First leaf walk checks the complete tree before any attached store sees a
  // configuration. This makes all construction failures atomic.
  when(stateReg === sDepthStart) {
    walkNodeReg := depthLeafReg
    walkLengthReg := 0.U
    stateReg := sDepthWalk
  }

  when(stateReg === sDepthWalk) {
    when(walkNodeReg === cfgReg.rootIndex) {
      when(depthLeafReg +& 1.U === cfgReg.entryCount) {
        stateReg := sPublishCfg
      }.otherwise {
        depthLeafReg := depthLeafReg + 1.U
        stateReg := sDepthStart
      }
    }.elsewhen(walkLengthReg === maxCodeBits.U) {
      abort(StreamStatus.CapacityExceeded)
    }.otherwise {
      walkLengthReg := walkLengthReg + 1.U
      walkNodeReg := parentIndexReg(walkNodeReg)
    }
  }

  when(io.storeCfg.fire) {
    emitIndexReg := 0.U
    stateReg := sEmitHistogram
  }

  when(io.histogramOut.fire) {
    when(emitIndexReg.pad(EntryCountBits) + 1.U === cfgReg.entryCount) {
      emitIndexReg := 0.U
      stateReg := sEmitTree
    }.otherwise {
      emitIndexReg := emitIndexReg + 1.U
    }
  }

  when(io.treeOut.fire) {
    when(emitIndexReg.pad(NodeCountBits) + 1.U === cfgReg.nodeCount) {
      codeLeafReg := 0.U
      stateReg := sCodeStart
    }.otherwise {
      emitIndexReg := emitIndexReg + 1.U
    }
  }

  // The second leaf walk constructs one right-aligned code at a time. No
  // complete codebook record or parallel lookup network is retained.
  when(stateReg === sCodeStart) {
    walkNodeReg := codeLeafReg
    walkLengthReg := 0.U
    walkCodeReg := 0.U
    stateReg := sCodeWalk
  }

  when(stateReg === sCodeWalk) {
    when(walkNodeReg === cfgReg.rootIndex) {
      stateReg := sEmitCode
    }.otherwise {
      assert(walkLengthReg < maxCodeBits.U)
      when(parentIsRightReg(walkNodeReg)) {
        walkCodeReg :=
          walkCodeReg | (1.U(maxCodeBits.W) << walkLengthReg)
      }
      walkLengthReg := walkLengthReg + 1.U
      walkNodeReg := parentIndexReg(walkNodeReg)
    }
  }

  when(io.codebookOut.fire) {
    when(codeLeafReg +& 1.U === cfgReg.entryCount) {
      stateReg := sIdle
    }.otherwise {
      codeLeafReg := codeLeafReg + 1.U
      stateReg := sCodeStart
    }
  }
}

/**
  * Connected production-capacity characterization target. The streamed
  * producer writes directly into the addressed artifact store; only the
  * store's scalar descriptor and narrow read/release ports cross the boundary.
  */
class SparseHuffmanArtifactProducedStore(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16,
    val useExplicitBlockRam: Boolean = false,
    val registerCodebookWrites: Boolean = false
) extends Module {
  require(symbolBits >= 1 && symbolBits <= Int.MaxValue - 1)
  require(
    maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1
  )
  require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSymbols)
  require(maxCodeEntries <= Int.MaxValue / 2)
  require((BigInt(maxCodeEntries) - 1).bitLength <= symbolBits)
  require(maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1)
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  private val EntryAddressBits =
    math.max(1, log2Ceil(maxCodeEntries))
  private val NodeAddressBits =
    math.max(1, log2Ceil(2 * maxCodeEntries - 1))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseHuffmanArtifactStoreConfig(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    )))
    val histogramIn = Flipped(Decoupled(new SparseSymbolFrequencyBeat(
      symbolBits, maxFrameSymbols, maxCodeEntries
    )))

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

  private val producer = Module(new SparseHuffmanArtifactProducerStreamed(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    metadataBits,
    frameIdBits
  ))
  private val store = Module(new SparseHuffmanArtifactStoreAddressed(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    metadataBits,
    frameIdBits,
    useExplicitBlockRam = useExplicitBlockRam,
    registerCodebookWrites = registerCodebookWrites
  ))

  producer.io.cfg <> io.cfg
  producer.io.histogramIn <> io.histogramIn
  // One-entry elastic links prevent the producer's emitted-index/control cone
  // from directly driving the store's validation counters and memory enables.
  // They add only boundary latency; ordering and backpressure remain exact.
  store.io.cfg <> Queue(
    producer.io.storeCfg, entries = 1, pipe = false, flow = false)
  store.io.histogramIn <> Queue(
    producer.io.histogramOut, entries = 1, pipe = false, flow = false)
  store.io.treeIn <> Queue(
    producer.io.treeOut, entries = 1, pipe = false, flow = false)
  store.io.codebookIn <> Queue(
    producer.io.codebookOut, entries = 1, pipe = false, flow = false)

  io.descriptor <> store.io.descriptor
  store.io.histogramRead <> io.histogramRead
  io.histogramOut <> store.io.histogramOut
  store.io.codebookRead <> io.codebookRead
  io.codebookOut <> store.io.codebookOut
  store.io.treeRead <> io.treeRead
  io.treeOut <> store.io.treeOut
  store.io.release <> io.release

  io.error.valid := producer.io.error.valid || store.io.error.valid
  io.error.bits := Mux(
    producer.io.error.valid,
    producer.io.error.bits,
    store.io.error.bits
  )
  io.busy := producer.io.busy || !store.io.cfg.ready
}

object EmitSparseHuffmanArtifactProducerStreamed4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanArtifactProducerStreamed(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32
    ),
    Array(
      "--target-dir",
      "build/sparse_huffman_artifact_producer_streamed_4096x128"
    )
  )
}

object EmitSparseHuffmanArtifactProducedStore4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanArtifactProducedStore(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/sparse_huffman_artifact_produced_store_4096x128"
    )
  )
}

