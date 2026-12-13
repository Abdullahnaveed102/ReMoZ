/*
 * ReMoZ | hpez | HpezFp32EntropyArtifactScheduler16x16
 *
 * Builds and reuses HPEZ's UInt16 quantization-index Huffman artifacts.
 * - RTL emitter: EmitHpezFp32EntropyArtifactScheduler16x16.
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.coding.{
  DenseSideAddressedSymbolReplay,
  SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram,
  SparseWideHuffmanArtifactPhaseScheduler
}
import modularhwcomp.protocol._

/**
  * Builds and reuses HPEZ's UInt16 quantization-index Huffman artifacts.
  *
  * The input descriptor and addressed dense channel belong to the retained
  * HPEZ quantized-artifact store. A generic replay bridge first streams all 256
  * indices into the generic sparse histogram/tree/codebook store. The generic
  * wide scheduler then computes exact entropy cost and, if requested, emits a
  * preorder tree followed by MSB-first payload bits from a second index replay.
  *
  * Huffman metadata retains the source's four binary64 level bounds in bits
  * 255:0 and the 9-bit unpredictable count in bits 264:256. This scheduler
  * owns only its internal Huffman store; the caller must separately release
  * the upstream HPEZ dense/side store after `complete`.
  */
class HpezFp32EntropyArtifactScheduler16x16 extends Module {
  private val SymbolBits = 16
  private val FrameSamples = 256
  private val MaxEntries = 256
  private val MaxCodeBits = 16
  private val SourceMetadataBits = 256
  private val EntropyMetadataBits = 265
  private val AddressBits = 8
  private val MaxNodes = 2 * MaxEntries - 1
  private val NodeAddressBits = log2Ceil(MaxNodes)

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(new DenseSideFrameMetadata(
      FrameSamples, FrameSamples, 16, SourceMetadataBits)))
    val denseRead = Decoupled(UInt(AddressBits.W))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(SymbolBits)))

    val artifact = Decoupled(new SparseHuffmanArtifactDescriptor(
      SymbolBits, FrameSamples, MaxEntries, EntropyMetadataBits, 16))
    val entropy = Decoupled(new SparseHuffmanEntropyBitCountResult(
      FrameSamples, MaxEntries, MaxCodeBits, 16))
    val reuse = Flipped(Decoupled(
      new SparseHuffmanArtifactReuseCommand(16)))
    val tree = Decoupled(
      new HuffmanTreePreorderBeat(SymbolBits, MaxEntries))
    val bits = Decoupled(new EntropyBitBeat)
    val release = Flipped(Decoupled(UInt(16.W)))

    val complete = Valid(UInt(16.W))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val replay = withReset(childReset) {
    Module(new DenseSideAddressedSymbolReplay(
      symbolBits = SymbolBits,
      sideBits = 32,
      maxFrameItems = FrameSamples,
      maxSideItems = FrameSamples,
      frameIdBits = 16,
      metadataBits = SourceMetadataBits,
      sideSentinel = Some(0)))
  }
  private val store = withReset(childReset) {
    Module(new SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
      symbolBits = SymbolBits,
      maxFrameSymbols = FrameSamples,
      maxCodeEntries = MaxEntries,
      maxCodeBits = MaxCodeBits,
      metadataBits = EntropyMetadataBits,
      frameIdBits = 16,
      useExplicitBlockRam = true,
      registerCodebookWrites = false,
      deriveMetadataFromZeroSymbol = false,
      useDenseCounterHistogram = false))
  }
  private val scheduler = withReset(childReset) {
    Module(new SparseWideHuffmanArtifactPhaseScheduler(
      symbolBits = SymbolBits,
      maxFrameSymbols = FrameSamples,
      maxCodeEntries = MaxEntries,
      maxCodeBits = MaxCodeBits,
      metadataBits = EntropyMetadataBits,
      frameIdBits = 16,
      validateTreeTraversal = false,
      validateCodebook = false))
  }

  private val ownerDescriptorReg = Reg(new DenseSideFrameMetadata(
    FrameSamples, FrameSamples, 16, SourceMetadataBits))
  private val ownerActiveReg = RegInit(false.B)
  private val encodeReplayReg = RegInit(false.B)
  private val schedulerCompleteReg = RegInit(false.B)
  private val artifactReg = Reg(new SparseHuffmanArtifactDescriptor(
    SymbolBits, FrameSamples, MaxEntries, EntropyMetadataBits, 16))
  private val artifactValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  abortChildrenReg := false.B
  errorValidReg := false.B

  private val initialDescriptorInvalid =
    io.descriptor.bits.denseCount =/= FrameSamples.U ||
      io.descriptor.bits.sideCount > FrameSamples.U
  private val initialReady =
    !ownerActiveReg && replay.io.descriptor.ready && store.io.cfg.ready
  io.descriptor.ready := Mux(
    io.descriptor.valid && initialDescriptorInvalid,
    !ownerActiveReg,
    initialReady)

  private val initialLaunch =
    io.descriptor.valid && !initialDescriptorInvalid && !ownerActiveReg
  store.io.cfg.valid := initialLaunch && replay.io.descriptor.ready
  store.io.cfg.bits.frameId := io.descriptor.bits.frameId
  store.io.cfg.bits.symbolCount := io.descriptor.bits.denseCount
  store.io.cfg.bits.metadata := Cat(
    io.descriptor.bits.sideCount, io.descriptor.bits.metadata)

  private val reuseFrameMatches =
    io.reuse.bits.frameId === ownerDescriptorReg.frameId
  private val encodeReplayLaunch =
    ownerActiveReg && io.reuse.valid && io.reuse.bits.encode &&
      reuseFrameMatches && scheduler.io.reuse.ready
  replay.io.descriptor.valid :=
    (initialLaunch && store.io.cfg.ready) || encodeReplayLaunch
  replay.io.descriptor.bits := Mux(
    ownerActiveReg, ownerDescriptorReg, io.descriptor.bits)

  when(io.descriptor.fire) {
    when(initialDescriptorInvalid) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      ownerDescriptorReg := io.descriptor.bits
      ownerActiveReg := true.B
      encodeReplayReg := false.B
      schedulerCompleteReg := false.B
      artifactValidReg := false.B
    }
  }

  io.denseRead.valid := replay.io.denseRead.valid
  io.denseRead.bits := replay.io.denseRead.bits
  replay.io.denseRead.ready := io.denseRead.ready
  replay.io.denseIn.valid := io.denseIn.valid
  replay.io.denseIn.bits := io.denseIn.bits
  io.denseIn.ready := replay.io.denseIn.ready

  store.io.in.valid := replay.io.out.valid && !encodeReplayReg
  store.io.in.bits := replay.io.out.bits
  scheduler.io.symbols.valid := replay.io.out.valid && encodeReplayReg
  scheduler.io.symbols.bits := replay.io.out.bits
  replay.io.out.ready := Mux(
    encodeReplayReg, scheduler.io.symbols.ready, store.io.in.ready)
  when(replay.io.out.fire && replay.io.out.bits.frameEnd && encodeReplayReg) {
    encodeReplayReg := false.B
  }

  scheduler.io.descriptor <> store.io.descriptor
  when(scheduler.io.descriptor.fire) {
    artifactReg := scheduler.io.descriptor.bits
    artifactValidReg := true.B
  }
  io.artifact.valid := artifactValidReg
  io.artifact.bits := artifactReg
  when(io.artifact.fire) {
    artifactValidReg := false.B
  }

  store.io.histogramRead <> scheduler.io.histogramRead
  scheduler.io.histogramIn <> store.io.histogramOut
  store.io.codebookRead <> scheduler.io.codebookRead
  scheduler.io.codebookIn <> store.io.codebookOut
  store.io.treeRead <> scheduler.io.treeRead
  scheduler.io.treeIn <> store.io.treeOut

  io.entropy <> scheduler.io.entropy
  io.tree <> scheduler.io.tree
  io.bits <> scheduler.io.bits

  private val encodeNeedsReplay =
    io.reuse.bits.encode && reuseFrameMatches
  scheduler.io.reuse.valid := ownerActiveReg && io.reuse.valid &&
    Mux(encodeNeedsReplay, replay.io.descriptor.ready, true.B)
  scheduler.io.reuse.bits := io.reuse.bits
  io.reuse.ready := ownerActiveReg && scheduler.io.reuse.ready &&
    Mux(encodeNeedsReplay, replay.io.descriptor.ready, true.B)
  when(io.reuse.fire && encodeNeedsReplay) {
    encodeReplayReg := true.B
  }

  io.complete := scheduler.io.complete
  when(scheduler.io.complete.valid) {
    schedulerCompleteReg := true.B
  }

  store.io.release.valid := io.release.valid && ownerActiveReg &&
    schedulerCompleteReg && !artifactValidReg
  store.io.release.bits := io.release.bits
  io.release.ready := ownerActiveReg && schedulerCompleteReg &&
    !artifactValidReg && store.io.release.ready
  when(store.io.release.fire) {
    ownerActiveReg := false.B
    schedulerCompleteReg := false.B
    encodeReplayReg := false.B
  }

  private val childErrors = Seq(
    replay.io.error,
    store.io.error,
    scheduler.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  when(childError) {
    abortChildrenReg := true.B
    ownerActiveReg := false.B
    encodeReplayReg := false.B
    schedulerCompleteReg := false.B
    artifactValidReg := false.B
    errorValidReg := true.B
    errorStatusReg := childErrorStatus
  }

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := ownerActiveReg || artifactValidReg || replay.io.busy ||
    store.io.busy || scheduler.io.busy || abortChildrenReg
}

object EmitHpezFp32EntropyArtifactScheduler16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32EntropyArtifactScheduler16x16,
    Array(
      "--target-dir",
      "build/hpez_fp32_entropy_artifact_scheduler16x16"))
}
