/*
 * ReMoZ | storage | SparseHuffmanArtifactStoreAddressed
 *
 * Emits the production PEH/SZ3-capacity generic addressed artifact store.
 * - RTL emitter: EmitSparseHuffmanArtifactStoreAddressed4096x128.
 */

package modularhwcomp.storage

import chisel3._
import chisel3.experimental.{ChiselAnnotation, annotate}
import chisel3.util._
import firrtl.AttributeAnnotation
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Retains one validated sparse-Huffman histogram, codebook, and tree behind
  * scalar ownership metadata and narrow addressed ports.
  *
  * The three artifact streams may arrive independently after one configuration
  * command. Exact indices and frame markers are checked while each used entry
  * is written directly into its own synchronous memory. The descriptor becomes
  * visible only when all streams are structurally complete; clients may then
  * reread artifacts in any order until the matching frame owner releases them.
  *
  * This is a generic storage and scheduling primitive. It intentionally does
  * not construct or serialize Huffman artifacts, and its metadata field has no
  * family-specific interpretation. Whole-record builders remain semantic
  * oracles while production producers and consumers migrate to these streams.
  */
class SparseHuffmanArtifactStoreAddressed(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16,
    val useBlockRamHint: Boolean = false,
    val useExplicitBlockRam: Boolean = false,
    val registerCodebookWrites: Boolean = false
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 2)
  require(maxCodeEntries <= maxFrameSymbols)
  require(maxCodeBits >= 1)
  require(metadataBits >= 1)
  require(frameIdBits >= 1)
  require(!(useBlockRamHint && useExplicitBlockRam),
    "inferred-memory hint and explicit block RAM are separate candidates")

  private val MaxNodes = 2 * maxCodeEntries - 1
  private val SymbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val EntryCountBits = log2Ceil(maxCodeEntries + 1)
  private val EntryAddressBits = math.max(1, log2Ceil(maxCodeEntries))
  private val NodeCountBits = log2Ceil(MaxNodes + 1)
  private val NodeAddressBits = math.max(1, log2Ceil(MaxNodes))
  private val FrequencyBits = log2Ceil(maxFrameSymbols + 1)
  private val CodeLengthBits = log2Ceil(maxCodeBits + 1)
  private val HistogramBits = symbolBits + FrequencyBits
  private val CodebookBits = symbolBits + maxCodeBits + CodeLengthBits
  private val TreeBits = symbolBits + 3 + 2 * NodeAddressBits
  private val HistogramSumBits = FrequencyBits + 1

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseHuffmanArtifactStoreConfig(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    )))
    val histogramIn = Flipped(Decoupled(new SparseSymbolFrequencyBeat(
      symbolBits, maxFrameSymbols, maxCodeEntries)))
    val codebookIn = Flipped(Decoupled(new HuffmanCodebookEntryBeat(
      symbolBits, maxCodeEntries, maxCodeBits)))
    val treeIn = Flipped(Decoupled(new HuffmanTreeNodeBeat(
      symbolBits, maxCodeEntries)))

    val descriptor = Decoupled(new SparseHuffmanArtifactDescriptor(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    ))

    // Each port admits at most one outstanding request. This makes response
    // timing identical for inferred and explicit synchronous memories.
    val histogramRead = Flipped(Decoupled(UInt(EntryAddressBits.W)))
    val histogramOut = Decoupled(new SparseSymbolFrequencyBeat(
      symbolBits, maxFrameSymbols, maxCodeEntries))
    val codebookRead = Flipped(Decoupled(UInt(EntryAddressBits.W)))
    val codebookOut = Decoupled(new HuffmanCodebookEntryBeat(
      symbolBits, maxCodeEntries, maxCodeBits))
    val treeRead = Flipped(Decoupled(UInt(NodeAddressBits.W)))
    val treeOut = Decoupled(new HuffmanTreeNodeBeat(
      symbolBits, maxCodeEntries))

    val release = Flipped(Decoupled(UInt(frameIdBits.W)))
    val error = Valid(StreamStatus())
  })

  private val inferredHistogramMemory =
    if (useExplicitBlockRam) None
    else Some(SyncReadMem(maxCodeEntries, UInt(HistogramBits.W)))
  private val inferredCodebookMemory =
    if (useExplicitBlockRam) None
    else Some(SyncReadMem(maxCodeEntries, UInt(CodebookBits.W)))
  private val inferredTreeMemory =
    if (useExplicitBlockRam) None
    else Some(SyncReadMem(MaxNodes, UInt(TreeBits.W)))
  private val explicitHistogramMemory =
    if (useExplicitBlockRam)
      Some(Module(new ExplicitBlockRam1R1W(maxCodeEntries, HistogramBits)))
    else None
  private val explicitCodebookMemory =
    if (useExplicitBlockRam)
      Some(Module(new ExplicitBlockRam1R1W(maxCodeEntries, CodebookBits)))
    else None
  private val explicitTreeMemory =
    if (useExplicitBlockRam)
      Some(Module(new ExplicitBlockRam1R1W(MaxNodes, TreeBits)))
    else None

  explicitHistogramMemory.foreach(_.io.clock := clock)
  explicitCodebookMemory.foreach(_.io.clock := clock)
  explicitTreeMemory.foreach(_.io.clock := clock)

  if (useBlockRamHint) {
    Seq(
      inferredHistogramMemory.get,
      inferredCodebookMemory.get,
      inferredTreeMemory.get
    ).foreach { memory =>
      annotate(new ChiselAnnotation {
        override def toFirrtl =
          AttributeAnnotation(memory.toTarget, "ram_style = \"block\"")
      })
    }
  }

  private val activeReg = RegInit(false.B)
  private val fullReg = RegInit(false.B)
  private val descriptorPendingReg = RegInit(false.B)

  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val symbolCountReg = Reg(UInt(SymbolCountBits.W))
  private val entryCountReg = Reg(UInt(EntryCountBits.W))
  private val symbolOffsetReg = Reg(UInt(symbolBits.W))
  private val stateNumReg = Reg(UInt((symbolBits + 1).W))
  private val nodeCountReg = Reg(UInt(NodeCountBits.W))
  private val rootIndexReg = Reg(UInt(NodeAddressBits.W))
  private val metadataReg = Reg(UInt(metadataBits.W))

  private val histogramCountReg = RegInit(0.U(EntryCountBits.W))
  private val codebookCountReg = RegInit(0.U(EntryCountBits.W))
  private val codebookCommittedCountReg =
    if (registerCodebookWrites)
      Some(RegInit(0.U(EntryCountBits.W))) else None
  private val codebookWritePendingReg =
    if (registerCodebookWrites) Some(RegInit(false.B)) else None
  private val codebookWriteAddressReg =
    if (registerCodebookWrites) Some(Reg(UInt(EntryAddressBits.W))) else None
  private val codebookWriteDataReg =
    if (registerCodebookWrites) Some(Reg(UInt(CodebookBits.W))) else None
  private val treeCountReg = RegInit(0.U(NodeCountBits.W))
  private val histogramTotalReg = RegInit(0.U(HistogramSumBits.W))
  private val previousHistogramSymbolReg = Reg(UInt(symbolBits.W))
  private val treeLeafCountReg = RegInit(0.U(NodeCountBits.W))

  private val histogramPendingReg = RegInit(false.B)
  private val histogramPendingAddressReg = Reg(UInt(EntryAddressBits.W))
  private val histogramOutputValidReg = RegInit(false.B)
  private val histogramOutputDataReg = Reg(UInt(HistogramBits.W))
  private val histogramOutputAddressReg = Reg(UInt(EntryAddressBits.W))

  private val codebookPendingReg = RegInit(false.B)
  private val codebookPendingAddressReg = Reg(UInt(EntryAddressBits.W))
  private val codebookOutputValidReg = RegInit(false.B)
  private val codebookOutputDataReg = Reg(UInt(CodebookBits.W))
  private val codebookOutputAddressReg = Reg(UInt(EntryAddressBits.W))

  private val treePendingReg = RegInit(false.B)
  private val treePendingAddressReg = Reg(UInt(NodeAddressBits.W))
  private val treeOutputValidReg = RegInit(false.B)
  private val treeOutputDataReg = Reg(UInt(TreeBits.W))
  private val treeOutputAddressReg = Reg(UInt(NodeAddressBits.W))

  io.cfg.ready := !activeReg && !fullReg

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
      io.cfg.bits.stateNum > ((BigInt(1) << symbolBits) + 1).U
  private val cfgError = io.cfg.fire && cfgInvalid

  io.histogramIn.ready :=
    activeReg && histogramCountReg < entryCountReg
  io.codebookIn.ready :=
    activeReg && codebookCountReg < entryCountReg
  io.treeIn.ready :=
    activeReg && treeCountReg < nodeCountReg

  private val histogramFire = io.histogramIn.fire
  private val codebookFire = io.codebookIn.fire
  private val treeFire = io.treeIn.fire
  private val histogramCountNext =
    histogramCountReg + histogramFire.asUInt
  private val codebookCountNext =
    codebookCountReg + codebookFire.asUInt
  private val treeCountNext =
    treeCountReg + treeFire.asUInt
  private val histogramTotalNext =
    histogramTotalReg +& io.histogramIn.bits.entry.frequency
  private val treeLeafCountNext =
    treeLeafCountReg + io.treeIn.bits.node.terminal.asUInt

  private val histogramExpectedStart = histogramCountReg === 0.U
  private val histogramExpectedEnd =
    histogramCountNext === entryCountReg
  private val histogramMarkerError = histogramFire && (
    io.histogramIn.bits.index =/=
      histogramCountReg(EntryAddressBits - 1, 0) ||
      io.histogramIn.bits.frameStart =/= histogramExpectedStart ||
      io.histogramIn.bits.frameEnd =/= histogramExpectedEnd
  )
  private val histogramValueError = histogramFire && (
    io.histogramIn.bits.entry.frequency === 0.U ||
      histogramTotalNext > symbolCountReg.pad(HistogramSumBits + 1) ||
      (histogramCountReg =/= 0.U &&
        io.histogramIn.bits.entry.symbol <= previousHistogramSymbolReg) ||
      (histogramExpectedEnd &&
        histogramTotalNext =/= symbolCountReg.pad(HistogramSumBits + 1))
  )
  private val histogramError =
    histogramMarkerError || histogramValueError

  private val codebookExpectedStart = codebookCountReg === 0.U
  private val codebookExpectedEnd =
    codebookCountNext === entryCountReg
  private val codebookCodeValid =
    io.codebookIn.bits.entry.bitLength =/= 0.U &&
      io.codebookIn.bits.entry.bitLength <= maxCodeBits.U &&
      (io.codebookIn.bits.entry.code >>
        io.codebookIn.bits.entry.bitLength) === 0.U
  private val codebookError = codebookFire && (
    io.codebookIn.bits.index =/=
      codebookCountReg(EntryAddressBits - 1, 0) ||
      io.codebookIn.bits.frameStart =/= codebookExpectedStart ||
      io.codebookIn.bits.frameEnd =/= codebookExpectedEnd ||
      !codebookCodeValid
  )

  private val treeExpectedStart = treeCountReg === 0.U
  private val treeExpectedEnd = treeCountNext === nodeCountReg
  private val treeNode = io.treeIn.bits.node
  private val treeLeafValid =
    !treeNode.leftValid && !treeNode.rightValid
  private val treeInternalValid =
    treeNode.leftValid && treeNode.rightValid &&
      treeNode.symbol === 0.U &&
      treeNode.leftIndex =/= treeNode.rightIndex &&
      treeNode.leftIndex.pad(NodeCountBits) < treeCountReg &&
      treeNode.rightIndex.pad(NodeCountBits) < treeCountReg
  private val treeStructureValid =
    Mux(treeNode.terminal, treeLeafValid, treeInternalValid)
  private val treeError = treeFire && (
    io.treeIn.bits.index =/= treeCountReg(NodeAddressBits - 1, 0) ||
      io.treeIn.bits.frameStart =/= treeExpectedStart ||
      io.treeIn.bits.frameEnd =/= treeExpectedEnd ||
      !treeStructureValid ||
      (treeExpectedEnd &&
        treeLeafCountNext =/= entryCountReg.pad(NodeCountBits))
  )

  private val immediateCodebookWriteEnable =
    codebookFire && !codebookError
  codebookWritePendingReg.foreach(_ := false.B)
  when(immediateCodebookWriteEnable) {
    codebookWritePendingReg.foreach(_ := true.B)
    codebookWriteAddressReg.foreach(_ :=
      codebookCountReg(EntryAddressBits - 1, 0))
    codebookWriteDataReg.foreach(_ := io.codebookIn.bits.entry.asUInt)
  }
  when(codebookError) {
    codebookWritePendingReg.foreach(_ := false.B)
  }

  private val histogramWriteEnable = histogramFire && !histogramError
  private val codebookWriteEnable =
    codebookWritePendingReg.getOrElse(immediateCodebookWriteEnable)
  private val treeWriteEnable = treeFire && !treeError
  private val histogramWriteAddress =
    histogramCountReg(EntryAddressBits - 1, 0)
  private val codebookWriteAddress = codebookWriteAddressReg.getOrElse(
    codebookCountReg(EntryAddressBits - 1, 0))
  private val treeWriteAddress =
    treeCountReg(NodeAddressBits - 1, 0)
  private val histogramWriteData =
    io.histogramIn.bits.entry.asUInt
  private val codebookWriteData =
    codebookWriteDataReg.getOrElse(io.codebookIn.bits.entry.asUInt)
  private val treeWriteData =
    io.treeIn.bits.node.asUInt

  inferredHistogramMemory.foreach { memory =>
    when(histogramWriteEnable) {
      memory.write(histogramWriteAddress, histogramWriteData)
    }
  }
  inferredCodebookMemory.foreach { memory =>
    when(codebookWriteEnable) {
      memory.write(codebookWriteAddress, codebookWriteData)
    }
  }
  inferredTreeMemory.foreach { memory =>
    when(treeWriteEnable) {
      memory.write(treeWriteAddress, treeWriteData)
    }
  }
  explicitHistogramMemory.foreach { memory =>
    memory.io.writeEnable := histogramWriteEnable
    memory.io.writeAddress := histogramWriteAddress
    memory.io.writeData := histogramWriteData
  }
  explicitCodebookMemory.foreach { memory =>
    memory.io.writeEnable := codebookWriteEnable
    memory.io.writeAddress := codebookWriteAddress
    memory.io.writeData := codebookWriteData
  }
  explicitTreeMemory.foreach { memory =>
    memory.io.writeEnable := treeWriteEnable
    memory.io.writeAddress := treeWriteAddress
    memory.io.writeData := treeWriteData
  }

  io.descriptor.valid := fullReg && descriptorPendingReg
  io.descriptor.bits.frameId := frameIdReg
  io.descriptor.bits.symbolCount := symbolCountReg
  io.descriptor.bits.entryCount := entryCountReg
  io.descriptor.bits.symbolOffset := symbolOffsetReg
  io.descriptor.bits.stateNum := stateNumReg
  io.descriptor.bits.nodeCount := nodeCountReg
  io.descriptor.bits.rootIndex := rootIndexReg
  io.descriptor.bits.metadata := metadataReg

  private val readable = fullReg && !descriptorPendingReg
  private val releaseCanProceed =
    readable &&
      !histogramPendingReg && !histogramOutputValidReg &&
      !codebookPendingReg && !codebookOutputValidReg &&
      !treePendingReg && !treeOutputValidReg &&
      !io.histogramRead.valid && !io.codebookRead.valid &&
      !io.treeRead.valid
  io.release.ready := releaseCanProceed
  private val releaseMismatch =
    io.release.fire && io.release.bits =/= frameIdReg

  private val histogramOutputSpace =
    !histogramOutputValidReg || io.histogramOut.ready
  io.histogramRead.ready :=
    readable && !io.release.valid &&
      !histogramPendingReg && histogramOutputSpace
  private val histogramAddressValid =
    io.histogramRead.bits.pad(EntryCountBits) < entryCountReg
  private val invalidHistogramRead =
    io.histogramRead.fire && !histogramAddressValid
  private val histogramReadEnable =
    io.histogramRead.fire && histogramAddressValid
  private val histogramReadData = WireDefault(0.U(HistogramBits.W))
  inferredHistogramMemory.foreach { memory =>
    histogramReadData :=
      memory.read(io.histogramRead.bits, histogramReadEnable)
  }
  explicitHistogramMemory.foreach { memory =>
    memory.io.readEnable := histogramReadEnable
    memory.io.readAddress := io.histogramRead.bits
    histogramReadData := memory.io.readData
  }

  private val codebookOutputSpace =
    !codebookOutputValidReg || io.codebookOut.ready
  io.codebookRead.ready :=
    readable && !io.release.valid &&
      !codebookPendingReg && codebookOutputSpace
  private val codebookAddressValid =
    io.codebookRead.bits.pad(EntryCountBits) < entryCountReg
  private val invalidCodebookRead =
    io.codebookRead.fire && !codebookAddressValid
  private val codebookReadEnable =
    io.codebookRead.fire && codebookAddressValid
  private val codebookReadData = WireDefault(0.U(CodebookBits.W))
  inferredCodebookMemory.foreach { memory =>
    codebookReadData :=
      memory.read(io.codebookRead.bits, codebookReadEnable)
  }
  explicitCodebookMemory.foreach { memory =>
    memory.io.readEnable := codebookReadEnable
    memory.io.readAddress := io.codebookRead.bits
    codebookReadData := memory.io.readData
  }

  private val treeOutputSpace =
    !treeOutputValidReg || io.treeOut.ready
  io.treeRead.ready :=
    readable && !io.release.valid &&
      !treePendingReg && treeOutputSpace
  private val treeAddressValid =
    io.treeRead.bits.pad(NodeCountBits) < nodeCountReg
  private val invalidTreeRead =
    io.treeRead.fire && !treeAddressValid
  private val treeReadEnable =
    io.treeRead.fire && treeAddressValid
  private val treeReadData = WireDefault(0.U(TreeBits.W))
  inferredTreeMemory.foreach { memory =>
    treeReadData := memory.read(io.treeRead.bits, treeReadEnable)
  }
  explicitTreeMemory.foreach { memory =>
    memory.io.readEnable := treeReadEnable
    memory.io.readAddress := io.treeRead.bits
    treeReadData := memory.io.readData
  }

  io.histogramOut.valid := histogramOutputValidReg
  io.histogramOut.bits.index := histogramOutputAddressReg
  io.histogramOut.bits.entry :=
    histogramOutputDataReg.asTypeOf(
      new SparseSymbolFrequency(symbolBits, maxFrameSymbols))
  io.histogramOut.bits.frameStart := histogramOutputAddressReg === 0.U
  io.histogramOut.bits.frameEnd :=
    histogramOutputAddressReg.pad(EntryCountBits) + 1.U === entryCountReg

  io.codebookOut.valid := codebookOutputValidReg
  io.codebookOut.bits.index := codebookOutputAddressReg
  io.codebookOut.bits.entry :=
    codebookOutputDataReg.asTypeOf(
      new HuffmanCodeEntry(symbolBits, maxCodeBits))
  io.codebookOut.bits.frameStart := codebookOutputAddressReg === 0.U
  io.codebookOut.bits.frameEnd :=
    codebookOutputAddressReg.pad(EntryCountBits) + 1.U === entryCountReg

  io.treeOut.valid := treeOutputValidReg
  io.treeOut.bits.index := treeOutputAddressReg
  io.treeOut.bits.node :=
    treeOutputDataReg.asTypeOf(
      new HuffmanTreeNode(symbolBits, maxCodeEntries))
  io.treeOut.bits.frameStart := treeOutputAddressReg === 0.U
  io.treeOut.bits.frameEnd :=
    treeOutputAddressReg.pad(NodeCountBits) + 1.U === nodeCountReg

  when(io.descriptor.fire) {
    descriptorPendingReg := false.B
  }
  when(io.histogramOut.fire) {
    histogramOutputValidReg := false.B
  }
  when(io.codebookOut.fire) {
    codebookOutputValidReg := false.B
  }
  when(io.treeOut.fire) {
    treeOutputValidReg := false.B
  }

  when(histogramReadEnable) {
    histogramPendingReg := true.B
    histogramPendingAddressReg := io.histogramRead.bits
  }
  when(histogramPendingReg) {
    histogramPendingReg := false.B
    histogramOutputValidReg := true.B
    histogramOutputDataReg := histogramReadData
    histogramOutputAddressReg := histogramPendingAddressReg
  }
  when(codebookReadEnable) {
    codebookPendingReg := true.B
    codebookPendingAddressReg := io.codebookRead.bits
  }
  when(codebookPendingReg) {
    codebookPendingReg := false.B
    codebookOutputValidReg := true.B
    codebookOutputDataReg := codebookReadData
    codebookOutputAddressReg := codebookPendingAddressReg
  }
  when(treeReadEnable) {
    treePendingReg := true.B
    treePendingAddressReg := io.treeRead.bits
  }
  when(treePendingReg) {
    treePendingReg := false.B
    treeOutputValidReg := true.B
    treeOutputDataReg := treeReadData
    treeOutputAddressReg := treePendingAddressReg
  }

  when(io.cfg.fire) {
    histogramCountReg := 0.U
    codebookCountReg := 0.U
    codebookCommittedCountReg.foreach(_ := 0.U)
    codebookWritePendingReg.foreach(_ := false.B)
    treeCountReg := 0.U
    histogramTotalReg := 0.U
    treeLeafCountReg := 0.U
    histogramPendingReg := false.B
    histogramOutputValidReg := false.B
    codebookPendingReg := false.B
    codebookOutputValidReg := false.B
    treePendingReg := false.B
    treeOutputValidReg := false.B
    when(cfgInvalid) {
      activeReg := false.B
    }.otherwise {
      activeReg := true.B
      frameIdReg := io.cfg.bits.frameId
      symbolCountReg := io.cfg.bits.symbolCount
      entryCountReg := io.cfg.bits.entryCount
      symbolOffsetReg := io.cfg.bits.symbolOffset
      stateNumReg := io.cfg.bits.stateNum
      nodeCountReg := io.cfg.bits.nodeCount
      rootIndexReg := io.cfg.bits.rootIndex
      metadataReg := io.cfg.bits.metadata
    }
  }

  private val histogramCompleteNext =
    histogramCountNext === entryCountReg
  private val codebookCommittedCountNext =
    codebookCommittedCountReg.map(_ + codebookWriteEnable.asUInt)
      .getOrElse(codebookCountNext)
  private val codebookCompleteNext =
    codebookCommittedCountNext === entryCountReg
  private val treeCompleteNext =
    treeCountNext === nodeCountReg
  private val allCompleteNext =
    histogramCompleteNext && codebookCompleteNext && treeCompleteNext

  when(activeReg) {
    when(histogramFire && !histogramError) {
      histogramCountReg := histogramCountNext
      histogramTotalReg :=
        histogramTotalNext(HistogramSumBits - 1, 0)
      previousHistogramSymbolReg := io.histogramIn.bits.entry.symbol
    }
    when(codebookFire && !codebookError) {
      codebookCountReg := codebookCountNext
    }
    codebookCommittedCountReg.foreach { committedCount =>
      when(codebookWriteEnable) {
        committedCount := codebookCommittedCountNext
      }
    }
    when(treeFire && !treeError) {
      treeCountReg := treeCountNext
      treeLeafCountReg := treeLeafCountNext
    }

    when(histogramError || codebookError || treeError) {
      activeReg := false.B
    }.elsewhen(allCompleteNext) {
      activeReg := false.B
      fullReg := true.B
      descriptorPendingReg := true.B
    }
  }

  when(io.release.fire && !releaseMismatch) {
    fullReg := false.B
    descriptorPendingReg := false.B
  }

  io.error.valid :=
    cfgError || histogramError || codebookError || treeError ||
      invalidHistogramRead || invalidCodebookRead || invalidTreeRead ||
      releaseMismatch
  io.error.bits := Mux(
    cfgError,
    StreamStatus.UnsupportedConfig,
    StreamStatus.ProtocolViolation
  )
}

/** Emits the production PEH/SZ3-capacity generic addressed artifact store. */
object EmitSparseHuffmanArtifactStoreAddressed4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanArtifactStoreAddressed(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      frameIdBits = 16,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/sparse_huffman_artifact_store_addressed_4096x128"
    )
  )
}
