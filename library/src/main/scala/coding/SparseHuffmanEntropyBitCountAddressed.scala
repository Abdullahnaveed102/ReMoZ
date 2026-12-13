/*
 * ReMoZ | coding | SparseHuffmanEntropyBitCountAddressed
 *
 * - Inputs: descriptor, histogramIn, codebookIn.
 * - Outputs: histogramRead, codebookRead, out, error, busy.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._
import modularhwcomp.storage.SparseHuffmanArtifactStoreAddressed

/**
  * Computes an exact Huffman bit count from narrow addressed artifact reads.
  *
  * The scalar descriptor starts one scan. Histogram and codebook entries are
  * requested independently at the same logical index, held through arbitrary
  * response stalls, validated as a pair, and accumulated before the next
  * address is issued. No complete histogram or codebook is copied into this
  * module, so storage capacity changes memory depth rather than record width.
  *
  * This module does not release the artifact store. The parent scheduler owns
  * release because tree serialization and prefix encoding may reread the same
  * artifact after candidate selection.
  */
class SparseHuffmanEntropyBitCountAddressed(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val maxCodeBits: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1)
  require(
    maxEntries >= 2 &&
      maxEntries <= maxFrameSymbols &&
      maxEntries <= Int.MaxValue / 2
  )
  require(
    (BigInt(maxEntries) - 1).bitLength <= symbolBits,
    "maxEntries exceeds the unsigned symbol alphabet"
  )
  require(maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1)
  require(
    BigInt(maxFrameSymbols) * BigInt(maxEntries) <= Int.MaxValue - 1,
    "frequency accumulator capacity exceeds the safe RTL +1 range"
  )
  require(
    BigInt(maxFrameSymbols) * BigInt(maxCodeBits) <= Int.MaxValue - 1,
    "weighted bit-count capacity exceeds the safe RTL +1 range"
  )
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  private val MaxNodes = 2 * maxEntries - 1
  private val EntryAddressBits = math.max(1, log2Ceil(maxEntries))
  private val EntryCountBits = log2Ceil(maxEntries + 1)
  private val SymbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val FrequencyAccBits =
    log2Ceil(maxFrameSymbols * maxEntries + 1)
  private val BitCountBits =
    log2Ceil(maxFrameSymbols * maxCodeBits + 1)
  private val BitCountAccBits = BitCountBits + 1
  private val MaxEntropyBits = maxFrameSymbols * maxCodeBits
  private val NodeCountBits = log2Ceil(MaxNodes + 1)

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(
      new SparseHuffmanArtifactDescriptor(
        symbolBits,
        maxFrameSymbols,
        maxEntries,
        metadataBits,
        frameIdBits
      )
    ))
    val histogramRead = Decoupled(UInt(EntryAddressBits.W))
    val histogramIn = Flipped(Decoupled(
      new SparseSymbolFrequencyBeat(
        symbolBits, maxFrameSymbols, maxEntries
      )
    ))
    val codebookRead = Decoupled(UInt(EntryAddressBits.W))
    val codebookIn = Flipped(Decoupled(
      new HuffmanCodebookEntryBeat(
        symbolBits, maxEntries, maxCodeBits
      )
    ))
    val out = Decoupled(new SparseHuffmanEntropyBitCountResult(
      maxFrameSymbols, maxEntries, maxCodeBits, frameIdBits
    ))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val activeReg = RegInit(false.B)
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorBitsReg = RegInit(StreamStatus.InternalError)

  // An error may arrive after both independent reads have been accepted but
  // before both responses return. Outstanding peer responses are consumed and
  // discarded before another descriptor is admitted, preventing a stale
  // response from poisoning recovery or blocking an attached store release.
  private val drainingReg = RegInit(false.B)
  private val drainHistogramReg = RegInit(false.B)
  private val drainCodebookReg = RegInit(false.B)

  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val symbolCountReg = Reg(UInt(SymbolCountBits.W))
  private val entryCountReg = Reg(UInt(EntryCountBits.W))
  private val entryIndexReg = RegInit(0.U(EntryAddressBits.W))

  private val histogramRequestSentReg = RegInit(false.B)
  private val codebookRequestSentReg = RegInit(false.B)
  private val histogramHeldReg = RegInit(false.B)
  private val codebookHeldReg = RegInit(false.B)
  private val histogramReg = Reg(new SparseSymbolFrequencyBeat(
    symbolBits, maxFrameSymbols, maxEntries
  ))
  private val codebookReg = Reg(new HuffmanCodebookEntryBeat(
    symbolBits, maxEntries, maxCodeBits
  ))

  // A validated pair is converted into a registered weighted contribution
  // before it reaches the accumulators. Besides making the store/consumer
  // boundary explicit, this prevents BRAM-response control from sharing the
  // multiply/accumulate timing path. The tradeoff is one scan cycle per
  // nonzero histogram entry; storage traffic and exact format semantics are
  // unchanged.
  private val pairPendingReg = RegInit(false.B)
  private val pendingFrequencyReg = Reg(UInt(SymbolCountBits.W))
  private val pendingBitCountReg = Reg(UInt(BitCountBits.W))
  private val pendingSymbolReg = Reg(UInt(symbolBits.W))
  private val pendingLastReg = RegInit(false.B)

  private val frequencyAccReg =
    RegInit(0.U(FrequencyAccBits.W))
  private val bitCountAccReg =
    RegInit(0.U(BitCountAccBits.W))
  private val previousSymbolReg = Reg(UInt(symbolBits.W))
  private val hasPreviousReg = RegInit(false.B)
  private val outReg = Reg(new SparseHuffmanEntropyBitCountResult(
    maxFrameSymbols, maxEntries, maxCodeBits, frameIdBits
  ))

  private val expectedNodeCount =
    (io.descriptor.bits.entryCount << 1) - 1.U
  private val descriptorInvalid =
    io.descriptor.bits.symbolCount === 0.U ||
      io.descriptor.bits.symbolCount > maxFrameSymbols.U ||
      io.descriptor.bits.entryCount === 0.U ||
      io.descriptor.bits.entryCount > maxEntries.U ||
      io.descriptor.bits.entryCount > io.descriptor.bits.symbolCount ||
      io.descriptor.bits.nodeCount =/= expectedNodeCount ||
      io.descriptor.bits.rootIndex.pad(NodeCountBits) + 1.U =/=
        io.descriptor.bits.nodeCount ||
      io.descriptor.bits.stateNum === 0.U ||
      io.descriptor.bits.stateNum >
        ((BigInt(1) << symbolBits) + 1).U

  io.descriptor.ready := !activeReg && !drainingReg && !outValidReg
  io.histogramRead.valid :=
    activeReg && !histogramRequestSentReg && !histogramHeldReg
  io.histogramRead.bits := entryIndexReg
  io.codebookRead.valid :=
    activeReg && !codebookRequestSentReg && !codebookHeldReg
  io.codebookRead.bits := entryIndexReg

  // Active scans consume unexpected responses so they can be reported. During
  // recovery only a previously accepted, still-outstanding response is ready;
  // it is discarded without generating a second error.
  io.histogramIn.ready :=
    (activeReg && !histogramHeldReg) ||
      (drainingReg && drainHistogramReg)
  io.codebookIn.ready :=
    (activeReg && !codebookHeldReg) ||
      (drainingReg && drainCodebookReg)

  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorBitsReg
  io.busy := activeReg || drainingReg || outValidReg

  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.descriptor.fire) {
    when(descriptorInvalid) {
      errorValidReg := true.B
      errorBitsReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      activeReg := true.B
      frameIdReg := io.descriptor.bits.frameId
      symbolCountReg := io.descriptor.bits.symbolCount
      entryCountReg := io.descriptor.bits.entryCount
      entryIndexReg := 0.U
      histogramRequestSentReg := false.B
      codebookRequestSentReg := false.B
      histogramHeldReg := false.B
      codebookHeldReg := false.B
      pairPendingReg := false.B
      drainingReg := false.B
      drainHistogramReg := false.B
      drainCodebookReg := false.B
      frequencyAccReg := 0.U
      bitCountAccReg := 0.U
      hasPreviousReg := false.B
    }
  }


  when(io.histogramRead.fire) {
    histogramRequestSentReg := true.B
  }
  when(io.codebookRead.fire) {
    codebookRequestSentReg := true.B
  }

  private val histogramResponseExpected =
    histogramRequestSentReg || io.histogramRead.fire
  private val codebookResponseExpected =
    codebookRequestSentReg || io.codebookRead.fire
  private val expectedStart = entryIndexReg === 0.U
  private val expectedEnd =
    entryIndexReg +& 1.U === entryCountReg

  private val histogramResponseInvalid =
    !histogramResponseExpected ||
      io.histogramIn.bits.index =/= entryIndexReg ||
      io.histogramIn.bits.frameStart =/= expectedStart ||
      io.histogramIn.bits.frameEnd =/= expectedEnd ||
      io.histogramIn.bits.entry.frequency === 0.U ||
      io.histogramIn.bits.entry.frequency > symbolCountReg ||
      (hasPreviousReg &&
        io.histogramIn.bits.entry.symbol <= previousSymbolReg)
  private val codebookResponseInvalid =
    !codebookResponseExpected ||
      io.codebookIn.bits.index =/= entryIndexReg ||
      io.codebookIn.bits.frameStart =/= expectedStart ||
      io.codebookIn.bits.frameEnd =/= expectedEnd ||
      io.codebookIn.bits.entry.bitLength === 0.U ||
      io.codebookIn.bits.entry.bitLength > maxCodeBits.U ||
      (io.codebookIn.bits.entry.code >>
        io.codebookIn.bits.entry.bitLength) =/= 0.U

  private val histogramResponseError =
    activeReg && io.histogramIn.fire && histogramResponseInvalid
  private val codebookResponseError =
    activeReg && io.codebookIn.fire && codebookResponseInvalid

  private val histogramDrainFire =
    drainingReg && drainHistogramReg && io.histogramIn.fire
  private val codebookDrainFire =
    drainingReg && drainCodebookReg && io.codebookIn.fire
  private val histogramDrainComplete =
    !drainHistogramReg || histogramDrainFire
  private val codebookDrainComplete =
    !drainCodebookReg || codebookDrainFire

  when(drainingReg) {
    when(histogramDrainFire) {
      drainHistogramReg := false.B
    }
    when(codebookDrainFire) {
      drainCodebookReg := false.B
    }
    when(histogramDrainComplete && codebookDrainComplete) {
      drainingReg := false.B
    }
  }

  when(io.histogramIn.fire && activeReg && !histogramResponseInvalid) {
    histogramReg := io.histogramIn.bits
    histogramHeldReg := true.B
  }
  when(io.codebookIn.fire && activeReg && !codebookResponseInvalid) {
    codebookReg := io.codebookIn.bits
    codebookHeldReg := true.B
  }

  private val pairReady = histogramHeldReg && codebookHeldReg
  private val pairInvalid =
    histogramReg.entry.symbol =/= codebookReg.entry.symbol
  private val entryBitCount =
    histogramReg.entry.frequency * codebookReg.entry.bitLength
  private val frequencyNext =
    frequencyAccReg +& pendingFrequencyReg
  private val bitCountNext =
    bitCountAccReg +& pendingBitCountReg
  private val finalTotalsInvalid =
    frequencyNext =/= symbolCountReg ||
      bitCountNext < symbolCountReg ||
      bitCountNext > MaxEntropyBits.U

  when(pairReady && !pairInvalid) {
    pairPendingReg := true.B
    pendingFrequencyReg := histogramReg.entry.frequency
    pendingBitCountReg := entryBitCount(BitCountBits - 1, 0)
    pendingSymbolReg := histogramReg.entry.symbol
    pendingLastReg := entryIndexReg +& 1.U === entryCountReg
    histogramHeldReg := false.B
    codebookHeldReg := false.B
  }

  when(pairPendingReg) {
    pairPendingReg := false.B
    when(pendingLastReg) {
      activeReg := false.B
      histogramRequestSentReg := false.B
      codebookRequestSentReg := false.B
      hasPreviousReg := false.B
      when(finalTotalsInvalid) {
        errorValidReg := true.B
        errorBitsReg := StreamStatus.ProtocolViolation
      }.otherwise {
        outReg.frameId := frameIdReg
        outReg.symbolCount := symbolCountReg
        outReg.entryCount := entryCountReg
        outReg.bitCount := bitCountNext(BitCountBits - 1, 0)
        outValidReg := true.B
      }
    }.otherwise {
      previousSymbolReg := pendingSymbolReg
      hasPreviousReg := true.B
      frequencyAccReg :=
        frequencyNext(FrequencyAccBits - 1, 0)
      bitCountAccReg :=
        bitCountNext(BitCountAccBits - 1, 0)
      entryIndexReg := entryIndexReg + 1.U
      histogramRequestSentReg := false.B
      codebookRequestSentReg := false.B
    }
  }

  private val pairError = pairReady && pairInvalid
  private val scanError =
    histogramResponseError || codebookResponseError || pairError
  private val histogramOutstandingAfterError =
    (histogramRequestSentReg || io.histogramRead.fire) &&
      !histogramHeldReg && !io.histogramIn.fire
  private val codebookOutstandingAfterError =
    (codebookRequestSentReg || io.codebookRead.fire) &&
      !codebookHeldReg && !io.codebookIn.fire

  when(scanError) {
    activeReg := false.B
    drainingReg :=
      histogramOutstandingAfterError || codebookOutstandingAfterError
    drainHistogramReg := histogramOutstandingAfterError
    drainCodebookReg := codebookOutstandingAfterError
    histogramRequestSentReg := false.B
    codebookRequestSentReg := false.B
    histogramHeldReg := false.B
    codebookHeldReg := false.B
    pairPendingReg := false.B
    hasPreviousReg := false.B
    errorValidReg := true.B
    errorBitsReg := StreamStatus.ProtocolViolation
  }
}

/**
  * Connected characterization target for addressed artifact storage and exact
  * entropy counting. It loads three narrow streams, forwards the store's scalar
  * descriptor to the addressed counter, and releases ownership only after the
  * result is accepted or an attached consumer detects an error.
  */
class SparseHuffmanArtifactStoredEntropyCounter(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val maxCodeBits: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16,
    val useExplicitBlockRam: Boolean = false
) extends Module {
  private val EntryAddressBits = math.max(1, log2Ceil(maxEntries))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseHuffmanArtifactStoreConfig(
      symbolBits, maxFrameSymbols, maxEntries, metadataBits, frameIdBits
    )))
    val histogramIn = Flipped(Decoupled(new SparseSymbolFrequencyBeat(
      symbolBits, maxFrameSymbols, maxEntries
    )))
    val codebookIn = Flipped(Decoupled(new HuffmanCodebookEntryBeat(
      symbolBits, maxEntries, maxCodeBits
    )))
    val treeIn = Flipped(Decoupled(new HuffmanTreeNodeBeat(
      symbolBits, maxEntries
    )))
    val out = Decoupled(new SparseHuffmanEntropyBitCountResult(
      maxFrameSymbols, maxEntries, maxCodeBits, frameIdBits
    ))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val store = Module(new SparseHuffmanArtifactStoreAddressed(
    symbolBits,
    maxFrameSymbols,
    maxEntries,
    maxCodeBits,
    metadataBits,
    frameIdBits,
    useExplicitBlockRam = useExplicitBlockRam
  ))
  private val counter = Module(new SparseHuffmanEntropyBitCountAddressed(
    symbolBits,
    maxFrameSymbols,
    maxEntries,
    maxCodeBits,
    metadataBits,
    frameIdBits
  ))

  store.io.cfg <> io.cfg
  store.io.histogramIn <> io.histogramIn
  store.io.codebookIn <> io.codebookIn
  store.io.treeIn <> io.treeIn
  counter.io.descriptor <> store.io.descriptor
  store.io.histogramRead <> counter.io.histogramRead
  counter.io.histogramIn <> store.io.histogramOut
  store.io.codebookRead <> counter.io.codebookRead
  counter.io.codebookIn <> store.io.codebookOut

  store.io.treeRead.valid := false.B
  store.io.treeRead.bits := 0.U
  store.io.treeOut.ready := false.B
  io.out <> counter.io.out

  private val frameBusyReg = RegInit(false.B)
  private val descriptorAcceptedReg = RegInit(false.B)
  private val releasePendingReg = RegInit(false.B)
  private val releaseFrameIdReg = Reg(UInt(frameIdBits.W))

  store.io.release.valid := releasePendingReg
  store.io.release.bits := releaseFrameIdReg

  private val storeError = store.io.error.valid
  private val counterError = counter.io.error.valid
  io.error.valid := storeError || counterError
  io.error.bits := Mux(storeError, store.io.error.bits, counter.io.error.bits)
  io.busy :=
    frameBusyReg || counter.io.busy || releasePendingReg

  when(io.cfg.fire) {
    frameBusyReg := true.B
    descriptorAcceptedReg := false.B
    releasePendingReg := false.B
    releaseFrameIdReg := io.cfg.bits.frameId
  }
  when(counter.io.descriptor.fire) {
    descriptorAcceptedReg := true.B
    releaseFrameIdReg := counter.io.descriptor.bits.frameId
  }
  when(io.out.fire) {
    releasePendingReg := true.B
    releaseFrameIdReg := io.out.bits.frameId
  }
  when(counterError) {
    releasePendingReg := descriptorAcceptedReg
    when(!descriptorAcceptedReg) {
      frameBusyReg := false.B
    }
  }
  when(storeError) {
    when(descriptorAcceptedReg) {
      releasePendingReg := true.B
    }.otherwise {
      frameBusyReg := false.B
      releasePendingReg := false.B
    }
  }
  when(store.io.release.fire) {
    frameBusyReg := false.B
    descriptorAcceptedReg := false.B
    releasePendingReg := false.B
  }
}

object EmitSparseHuffmanEntropyBitCountAddressed4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanEntropyBitCountAddressed(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32
    ),
    Array(
      "--target-dir",
      "build/sparse_huffman_entropy_bit_count_addressed_4096x128"
    )
  )
}

object EmitSparseHuffmanArtifactStoredEntropyCounter4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanArtifactStoredEntropyCounter(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/sparse_huffman_artifact_stored_entropy_counter_4096x128"
    )
  )
}
