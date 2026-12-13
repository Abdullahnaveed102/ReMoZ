/*
 * ReMoZ | hpez | HpezFp32EntropyByteScheduler16x16
 *
 * Converts the retained HPEZ Q2 Huffman artifacts into compact byte streams.
 * - RTL emitter: EmitHpezFp32EntropyByteScheduler16x16.
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.coding.MsbEntropyBitToByte
import modularhwcomp.formats.blockoffsethuffman.HuffmanTreePreorderByteSerializer
import modularhwcomp.protocol._

/**
  * Converts the retained HPEZ Q2 Huffman artifacts into compact byte streams.
  *
  * The family-specific child owns the two addressed replays and shared
  * histogram/tree/codebook scheduler. This layer contributes no new Huffman
  * algorithm: it composes the generic compact preorder-tree serializer and
  * generic MSB-first bit packer. Complete is delayed until the final entropy
  * byte is accepted, so releasing the retained artifact cannot race a buffered
  * terminal byte.
  *
  * This is the project HPEZ stream grammar, not the upstream QoZ in-memory
  * tree-array serialization. It preserves the same index Huffman algorithm and
  * exact reconstruction while avoiding upstream container-specific padding and
  * implementation-defined hash-table tie ordering.
  */
class HpezFp32EntropyByteScheduler16x16 extends Module {
  private val SymbolBits = 16
  private val FrameSamples = 256
  private val MaxEntries = 256
  private val MaxCodeBits = 16
  private val SourceMetadataBits = 256
  private val EntropyMetadataBits = 265
  private val AddressBits = 8
  private val MaxEntropyBits = FrameSamples * MaxCodeBits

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
    val treeBytes = Decoupled(new ByteBeat(1))
    val entropyBytes = Decoupled(new ByteBeat(1))
    val release = Flipped(Decoupled(UInt(16.W)))

    val complete = Valid(UInt(16.W))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val core = withReset(childReset) {
    Module(new HpezFp32EntropyArtifactScheduler16x16)
  }
  private val treeSerializer = withReset(childReset) {
    Module(new HuffmanTreePreorderByteSerializer(
      symbolBits = SymbolBits,
      sampleBits = SymbolBits,
      maxCodeEntries = MaxEntries))
  }
  private val entropyPacker = withReset(childReset) {
    Module(new MsbEntropyBitToByte(MaxEntropyBits, frameIdBits = 16))
  }

  core.io.descriptor <> io.descriptor
  io.denseRead <> core.io.denseRead
  core.io.denseIn <> io.denseIn
  io.artifact <> core.io.artifact
  io.entropy <> core.io.entropy

  private val entropyResultReg = Reg(new SparseHuffmanEntropyBitCountResult(
    FrameSamples, MaxEntries, MaxCodeBits, 16))
  private val entropyResultHeldReg = RegInit(false.B)
  when(io.entropy.fire) {
    entropyResultReg := io.entropy.bits
    entropyResultHeldReg := true.B
  }

  private val encodeRequested = io.reuse.bits.encode
  private val encodeCanLaunch =
    entropyResultHeldReg && entropyPacker.io.cfg.ready
  core.io.reuse.valid := io.reuse.valid &&
    (!encodeRequested || encodeCanLaunch)
  core.io.reuse.bits := io.reuse.bits
  io.reuse.ready := core.io.reuse.ready &&
    (!encodeRequested || encodeCanLaunch)

  private val encodeLaunch =
    io.reuse.fire && encodeRequested &&
      io.reuse.bits.frameId === entropyResultReg.frameId
  entropyPacker.io.cfg.valid := encodeLaunch
  entropyPacker.io.cfg.bits.frameId := io.reuse.bits.frameId
  entropyPacker.io.cfg.bits.bitCount := entropyResultReg.bitCount

  treeSerializer.io.in <> core.io.tree
  io.treeBytes <> treeSerializer.io.out
  entropyPacker.io.in <> core.io.bits
  io.entropyBytes <> entropyPacker.io.out
  entropyPacker.io.info.ready := true.B

  private val encodedTransactionReg = RegInit(false.B)
  private val logicalCompleteReg = RegInit(false.B)
  when(io.reuse.fire) {
    encodedTransactionReg := encodeRequested
    when(!encodeRequested) {
      entropyResultHeldReg := false.B
    }
  }
  private val analysisComplete =
    core.io.complete.valid && !encodedTransactionReg
  private val entropyByteComplete =
    io.entropyBytes.fire && io.entropyBytes.bits.frameEnd
  when(analysisComplete || entropyByteComplete) {
    logicalCompleteReg := true.B
  }
  when(entropyByteComplete) {
    encodedTransactionReg := false.B
    entropyResultHeldReg := false.B
  }

  io.complete.valid := analysisComplete || entropyByteComplete
  io.complete.bits := Mux(
    entropyByteComplete, entropyResultReg.frameId, core.io.complete.bits)

  core.io.release.valid := io.release.valid && logicalCompleteReg
  core.io.release.bits := io.release.bits
  io.release.ready := logicalCompleteReg && core.io.release.ready
  when(io.release.fire) {
    logicalCompleteReg := false.B
  }

  private val entropyInfoMismatch = entropyPacker.io.info.valid && (
    entropyPacker.io.info.bits.frameId =/= entropyResultReg.frameId ||
      entropyPacker.io.info.bits.bitCount =/= entropyResultReg.bitCount)
  private val childErrors = Seq(
    core.io.error,
    treeSerializer.io.error,
    entropyPacker.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  private val errorPendingReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  abortChildrenReg := false.B
  when(childError || entropyInfoMismatch) {
    errorPendingReg := true.B
    errorStatusReg := Mux(
      entropyInfoMismatch,
      StreamStatus.ProtocolViolation,
      childErrorStatus)
  }
  when(errorPendingReg) {
    abortChildrenReg := true.B
    encodedTransactionReg := false.B
    entropyResultHeldReg := false.B
    logicalCompleteReg := false.B
    errorPendingReg := false.B
  }

  io.error.valid := errorPendingReg
  io.error.bits := errorStatusReg
  io.busy := core.io.busy || treeSerializer.io.busy ||
    encodedTransactionReg || entropyResultHeldReg ||
    logicalCompleteReg || errorPendingReg
}

object EmitHpezFp32EntropyByteScheduler16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32EntropyByteScheduler16x16,
    Array(
      "--target-dir",
      "build/hpez_fp32_entropy_byte_scheduler16x16"))
}
