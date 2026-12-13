/*
 * ReMoZ | peh | PredictiveEscapeHuffmanArtifactScheduler
 *
 * PEH1 formatting boundary around one shared sparse-Huffman artifact store.
 * - RTL emitter: EmitPredictiveEscapeHuffmanArtifactScheduler4096x128.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding.{
  MsbEntropyBitToByte,
  SparseHuffmanArtifactPhaseScheduler,
  SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram
}
import modularhwcomp.protocol._

/**
  * PEH1 formatting boundary around one shared sparse-Huffman artifact store.
  *
  * The source dense-code stream builds the histogram, codebook, and tree once.
  * Exact entropy counting runs before the parent selects a mode. If Huffman is
  * selected, the same retained tree is emitted as compact PEH1 preorder bytes
  * and the same retained codebook encodes a replayed dense-symbol stream into
  * MSB-first entropy bytes. No histogram, codebook, tree, or frame-wide mapped
  * record crosses this module boundary.
  *
  * The physical store is released only through the explicit `release` port.
  * `complete` means analysis-only work has closed or the final entropy byte has
  * been accepted; it does not silently discard retained artifacts.
  */
class PredictiveEscapeHuffmanArtifactScheduler(
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val metadataBits: Int = 32,
    val useExplicitBlockRam: Boolean = true,
    val validateTreeTraversal: Boolean = false,
    val validateCodebook: Boolean = false,
    val registerCodebookWrites: Boolean = false,
    val deriveMetadataFromZeroSymbol: Boolean = false,
    val useDenseCounterHistogram: Boolean = false
) extends Module {
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)
  require(metadataBits >= 1)

  private val MaxEntropyBits = maxFrameSamples * maxCodeBits

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseHuffmanArtifactBuildConfig(
      7, maxFrameSamples, maxCodeEntries, metadataBits, 16
    )))
    val in = Flipped(Decoupled(new EntropySymbolBeat(7)))
    val artifact = Decoupled(new SparseHuffmanArtifactDescriptor(
      7, maxFrameSamples, maxCodeEntries, metadataBits, 16
    ))
    val entropy = Decoupled(new SparseHuffmanEntropyBitCountResult(
      maxFrameSamples, maxCodeEntries, maxCodeBits, 16
    ))
    val reuse = Flipped(Decoupled(
      new SparseHuffmanArtifactReuseCommand(16)
    ))
    val treeBytes = Decoupled(new ByteBeat(1))
    val symbols = Flipped(Decoupled(new EntropySymbolBeat(7)))
    val entropyBytes = Decoupled(new ByteBeat(1))
    val release = Flipped(Decoupled(UInt(16.W)))

    val complete = Valid(UInt(16.W))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val store = withReset(childReset) {
    Module(new SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
      symbolBits = 7,
      maxFrameSymbols = maxFrameSamples,
      maxCodeEntries = maxCodeEntries,
      maxCodeBits = maxCodeBits,
      metadataBits = metadataBits,
      frameIdBits = 16,
      useExplicitBlockRam = useExplicitBlockRam,
      registerCodebookWrites = registerCodebookWrites,
      deriveMetadataFromZeroSymbol = deriveMetadataFromZeroSymbol,
      useDenseCounterHistogram = useDenseCounterHistogram
    ))
  }
  private val scheduler = withReset(childReset) {
    Module(new SparseHuffmanArtifactPhaseScheduler(
      symbolBits = 7,
      maxFrameSymbols = maxFrameSamples,
      maxCodeEntries = maxCodeEntries,
      maxCodeBits = maxCodeBits,
      metadataBits = metadataBits,
      frameIdBits = 16,
      validateTreeTraversal = validateTreeTraversal,
      validateCodebook = validateCodebook
    ))
  }
  private val treeSerializer = withReset(childReset) {
    Module(new PredictiveEscapeTreePreorderByteSerializer(maxCodeEntries))
  }
  private val entropyPacker = withReset(childReset) {
    Module(new MsbEntropyBitToByte(MaxEntropyBits, frameIdBits = 16))
  }

  store.io.cfg <> io.cfg
  store.io.in <> io.in
  private val artifactDescriptorReg = Reg(
    new SparseHuffmanArtifactDescriptor(
      7, maxFrameSamples, maxCodeEntries, metadataBits, 16
    )
  )
  private val artifactDescriptorValidReg = RegInit(false.B)
  scheduler.io.descriptor.valid := store.io.descriptor.valid
  scheduler.io.descriptor.bits := store.io.descriptor.bits
  store.io.descriptor.ready := scheduler.io.descriptor.ready
  when(scheduler.io.descriptor.fire) {
    artifactDescriptorReg := scheduler.io.descriptor.bits
    artifactDescriptorValidReg := true.B
  }
  io.artifact.valid := artifactDescriptorValidReg
  io.artifact.bits := artifactDescriptorReg
  when(io.artifact.fire) {
    artifactDescriptorValidReg := false.B
  }
  store.io.histogramRead <> scheduler.io.histogramRead
  scheduler.io.histogramIn <> store.io.histogramOut
  store.io.codebookRead <> scheduler.io.codebookRead
  scheduler.io.codebookIn <> store.io.codebookOut
  store.io.treeRead <> scheduler.io.treeRead
  scheduler.io.treeIn <> store.io.treeOut
  store.io.release <> io.release

  io.entropy <> scheduler.io.entropy
  private val entropyResultReg = Reg(new SparseHuffmanEntropyBitCountResult(
    maxFrameSamples, maxCodeEntries, maxCodeBits, 16
  ))
  private val entropyResultHeldReg = RegInit(false.B)
  when(io.entropy.fire) {
    entropyResultReg := io.entropy.bits
    entropyResultHeldReg := true.B
  }

  private val encodeLaunch = io.reuse.bits.encode
  private val encodeCanLaunch =
    scheduler.io.reuse.ready && entropyPacker.io.cfg.ready &&
      entropyResultHeldReg
  io.reuse.ready := Mux(
    encodeLaunch,
    encodeCanLaunch,
    scheduler.io.reuse.ready
  )
  scheduler.io.reuse.valid := io.reuse.valid && Mux(
    encodeLaunch,
    entropyPacker.io.cfg.ready && entropyResultHeldReg,
    true.B
  )
  scheduler.io.reuse.bits := io.reuse.bits

  entropyPacker.io.cfg.valid :=
    io.reuse.valid && encodeLaunch && scheduler.io.reuse.ready &&
      entropyResultHeldReg
  entropyPacker.io.cfg.bits.frameId := io.reuse.bits.frameId
  entropyPacker.io.cfg.bits.bitCount := entropyResultReg.bitCount

  treeSerializer.io.in <> scheduler.io.tree
  io.treeBytes <> treeSerializer.io.out
  scheduler.io.symbols <> io.symbols
  entropyPacker.io.in <> scheduler.io.bits
  io.entropyBytes <> entropyPacker.io.out
  entropyPacker.io.info.ready := true.B

  private val encodedTransactionReg = RegInit(false.B)
  private val analysisCompleteReg = RegInit(false.B)
  private val analysisCompleteFrameReg = Reg(UInt(16.W))
  analysisCompleteReg := false.B
  when(io.reuse.fire) {
    encodedTransactionReg := io.reuse.bits.encode
    when(!io.reuse.bits.encode) {
      entropyResultHeldReg := false.B
    }
  }
  when(scheduler.io.complete.valid && !encodedTransactionReg) {
    analysisCompleteReg := true.B
    analysisCompleteFrameReg := scheduler.io.complete.bits
  }
  private val entropyByteComplete =
    io.entropyBytes.fire && io.entropyBytes.bits.frameEnd
  when(entropyByteComplete) {
    encodedTransactionReg := false.B
    entropyResultHeldReg := false.B
  }

  io.complete.valid := analysisCompleteReg || entropyByteComplete
  io.complete.bits := Mux(
    entropyByteComplete,
    entropyResultReg.frameId,
    analysisCompleteFrameReg
  )

  private val entropyInfoMismatch = entropyPacker.io.info.valid && (
    entropyPacker.io.info.bits.frameId =/= entropyResultReg.frameId ||
      entropyPacker.io.info.bits.bitCount =/= entropyResultReg.bitCount
  )
  private val childErrors = Seq(
    store.io.error,
    scheduler.io.error,
    treeSerializer.io.error,
    entropyPacker.io.error
  )
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits)
  )
  private val errorPendingReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)
  io.error.valid := errorPendingReg
  io.error.bits := errorStatusReg
  io.busy := store.io.busy || scheduler.io.busy ||
    treeSerializer.io.busy || encodedTransactionReg ||
    entropyResultHeldReg || artifactDescriptorValidReg || errorPendingReg

  abortChildrenReg := false.B
  when(childError || entropyInfoMismatch) {
    errorPendingReg := true.B
    errorStatusReg := Mux(
      entropyInfoMismatch,
      StreamStatus.ProtocolViolation,
      childErrorStatus
    )
  }
  when(errorPendingReg) {
    abortChildrenReg := true.B
    encodedTransactionReg := false.B
    entropyResultHeldReg := false.B
    artifactDescriptorValidReg := false.B
    errorPendingReg := false.B
  }
  when(io.cfg.fire) {
    artifactDescriptorValidReg := false.B
  }
  when(io.release.fire) {
    artifactDescriptorValidReg := false.B
  }
}

object EmitPredictiveEscapeHuffmanArtifactScheduler4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanArtifactScheduler(
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_artifact_scheduler_4096x128"
    )
  )
}
