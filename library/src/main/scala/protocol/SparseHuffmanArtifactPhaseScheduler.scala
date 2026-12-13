/*
 * ReMoZ | protocol | SparseHuffmanArtifactPhaseScheduler
 *
 * Shares one retained sparse-Huffman artifact set across its three clients.
 * - RTL emitter: EmitSparseHuffmanArtifactPhaseScheduler4096x128.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Shares one retained sparse-Huffman artifact set across its three clients.
  *
  * A scalar descriptor automatically launches exact entropy counting. After
  * that result is accepted, the parent either closes the transaction or asks
  * for encoding. Encoding traverses the retained tree first and then reloads
  * the retained codebook into the addressed prefix encoder. These serialized
  * phases are intentional: the entropy counter and prefix loader share the
  * store's single codebook read port, while the explicit phase boundary makes
  * store ownership and error recovery unambiguous.
  *
  * The scheduler never releases the physical store. It emits `complete` only
  * after an analysis-only command or the final encoded bit is accepted; the
  * parent remains responsible for releasing all stores as one transaction.
  */
class SparseHuffmanArtifactPhaseScheduler(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16,
    val validateTreeTraversal: Boolean = false,
    val validateCodebook: Boolean = false
) extends Module {
  require(symbolBits >= 1 && symbolBits <= 8)
  require(maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1)
  require(
    maxCodeEntries >= 2 &&
      maxCodeEntries <= maxFrameSymbols &&
      maxCodeEntries <= Int.MaxValue / 2
  )
  require(maxCodeEntries <= (1 << symbolBits))
  require(maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1)
  require(
    BigInt(maxFrameSymbols) * BigInt(maxCodeBits) <= Int.MaxValue,
    "maximum entropy-bit capacity exceeds the supported Int range"
  )
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  private val EntryAddressBits = math.max(1, log2Ceil(maxCodeEntries))
  private val MaxNodes = 2 * maxCodeEntries - 1
  private val NodeAddressBits = math.max(1, log2Ceil(MaxNodes))

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(
      new SparseHuffmanArtifactDescriptor(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        metadataBits,
        frameIdBits
      )
    ))

    val histogramRead = Decoupled(UInt(EntryAddressBits.W))
    val histogramIn = Flipped(Decoupled(
      new SparseSymbolFrequencyBeat(
        symbolBits, maxFrameSymbols, maxCodeEntries
      )
    ))
    val codebookRead = Decoupled(UInt(EntryAddressBits.W))
    val codebookIn = Flipped(Decoupled(
      new HuffmanCodebookEntryBeat(
        symbolBits, maxCodeEntries, maxCodeBits
      )
    ))
    val treeRead = Decoupled(UInt(NodeAddressBits.W))
    val treeIn = Flipped(Decoupled(
      new HuffmanTreeNodeBeat(symbolBits, maxCodeEntries)
    ))

    val entropy = Decoupled(new SparseHuffmanEntropyBitCountResult(
      maxFrameSymbols, maxCodeEntries, maxCodeBits, frameIdBits
    ))
    val reuse = Flipped(Decoupled(
      new SparseHuffmanArtifactReuseCommand(frameIdBits)
    ))
    val tree = Decoupled(
      new HuffmanTreePreorderBeat(symbolBits, maxCodeEntries)
    )
    val symbols = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val bits = Decoupled(new EntropyBitBeat)

    val complete = Valid(UInt(frameIdBits.W))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val counter = withReset(childReset) {
    Module(new SparseHuffmanEntropyBitCountAddressed(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      metadataBits,
      frameIdBits
    ))
  }
  private val traversal = withReset(childReset) {
    Module(new SparseHuffmanTreePreorderAddressed(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits,
      validateTraversal = validateTreeTraversal
    ))
  }
  private val prefix = withReset(childReset) {
    Module(new SparseHuffmanPrefixEncoderReadClient(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      metadataBits,
      frameIdBits,
      validateCodebook = validateCodebook
    ))
  }

  private val Seq(
    sIdle,
    sStartEntropy,
    sEntropy,
    sAwaitReuse,
    sStartTree,
    sTree,
    sStartPrefix,
    sPrefix,
    sDrainEntropy
  ) = Enum(9)
  private val stateReg = RegInit(sIdle)
  private val descriptorReg = Reg(new SparseHuffmanArtifactDescriptor(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    metadataBits,
    frameIdBits
  ))
  private val completeValidReg = RegInit(false.B)
  private val completeFrameIdReg = Reg(UInt(frameIdBits.W))
  private val errorValidReg = RegInit(false.B)
  private val errorBitsReg = RegInit(StreamStatus.InternalError)
  private val pendingErrorBitsReg = RegInit(StreamStatus.InternalError)

  abortChildrenReg := false.B
  completeValidReg := false.B
  errorValidReg := false.B

  io.descriptor.ready := stateReg === sIdle
  counter.io.descriptor.valid := stateReg === sStartEntropy
  counter.io.descriptor.bits := descriptorReg
  traversal.io.descriptor.valid := stateReg === sStartTree
  traversal.io.descriptor.bits := descriptorReg
  prefix.io.descriptor.valid := stateReg === sStartPrefix
  prefix.io.descriptor.bits := descriptorReg

  io.entropy.valid := stateReg === sEntropy && counter.io.out.valid
  io.entropy.bits := counter.io.out.bits
  counter.io.out.ready := stateReg === sEntropy && io.entropy.ready

  io.reuse.ready := stateReg === sAwaitReuse
  io.tree.valid := stateReg === sTree && traversal.io.out.valid
  io.tree.bits := traversal.io.out.bits
  traversal.io.out.ready := stateReg === sTree && io.tree.ready

  prefix.io.in.valid := stateReg === sPrefix && io.symbols.valid
  prefix.io.in.bits := io.symbols.bits
  io.symbols.ready := stateReg === sPrefix && prefix.io.in.ready
  io.bits.valid := stateReg === sPrefix && prefix.io.out.valid
  io.bits.bits := prefix.io.out.bits
  prefix.io.out.ready := stateReg === sPrefix && io.bits.ready

  // Histogram traffic remains connected while the counter drains every
  // response obligation accepted before a malformed peer was observed.
  private val entropyOwnsArtifactReads =
    stateReg === sEntropy || stateReg === sDrainEntropy
  io.histogramRead.valid :=
    entropyOwnsArtifactReads && counter.io.histogramRead.valid
  io.histogramRead.bits := counter.io.histogramRead.bits
  counter.io.histogramRead.ready :=
    entropyOwnsArtifactReads && io.histogramRead.ready
  counter.io.histogramIn.valid :=
    entropyOwnsArtifactReads && io.histogramIn.valid
  counter.io.histogramIn.bits := io.histogramIn.bits
  io.histogramIn.ready :=
    entropyOwnsArtifactReads && counter.io.histogramIn.ready

  // The single codebook port is time-shared by entropy and prefix phases.
  private val entropyOwnsCodebook = entropyOwnsArtifactReads
  private val prefixOwnsCodebook = stateReg === sPrefix
  io.codebookRead.valid := Mux(
    entropyOwnsCodebook,
    counter.io.codebookRead.valid,
    Mux(prefixOwnsCodebook, prefix.io.codebookRead.valid, false.B)
  )
  io.codebookRead.bits := Mux(
    entropyOwnsCodebook,
    counter.io.codebookRead.bits,
    prefix.io.codebookRead.bits
  )
  counter.io.codebookRead.ready :=
    entropyOwnsCodebook && io.codebookRead.ready
  prefix.io.codebookRead.ready :=
    prefixOwnsCodebook && io.codebookRead.ready
  counter.io.codebookIn.valid :=
    entropyOwnsCodebook && io.codebookIn.valid
  counter.io.codebookIn.bits := io.codebookIn.bits
  prefix.io.codebookIn.valid :=
    prefixOwnsCodebook && io.codebookIn.valid
  prefix.io.codebookIn.bits := io.codebookIn.bits
  io.codebookIn.ready := Mux(
    entropyOwnsCodebook,
    counter.io.codebookIn.ready,
    Mux(prefixOwnsCodebook, prefix.io.codebookIn.ready, false.B)
  )

  io.treeRead.valid := stateReg === sTree && traversal.io.treeRead.valid
  io.treeRead.bits := traversal.io.treeRead.bits
  traversal.io.treeRead.ready := stateReg === sTree && io.treeRead.ready
  traversal.io.treeIn.valid := stateReg === sTree && io.treeIn.valid
  traversal.io.treeIn.bits := io.treeIn.bits
  io.treeIn.ready := stateReg === sTree && traversal.io.treeIn.ready

  io.complete.valid := completeValidReg
  io.complete.bits := completeFrameIdReg
  io.error.valid := errorValidReg
  io.error.bits := errorBitsReg
  io.busy := stateReg =/= sIdle

  private val counterError =
    stateReg === sEntropy && counter.io.error.valid
  private val traversalError =
    stateReg === sTree && traversal.io.error.valid
  private val prefixError =
    stateReg === sPrefix && prefix.io.error.valid

  private def abort(status: StreamStatus.Type): Unit = {
    stateReg := sIdle
    abortChildrenReg := true.B
    errorValidReg := true.B
    errorBitsReg := status
  }

  when(io.descriptor.fire) {
    descriptorReg := io.descriptor.bits
    stateReg := sStartEntropy
  }
  when(stateReg === sStartEntropy && counter.io.descriptor.fire) {
    stateReg := sEntropy
  }
  when(io.entropy.fire) {
    stateReg := sAwaitReuse
  }

  private val reuseFrameMismatch =
    io.reuse.bits.frameId =/= descriptorReg.frameId
  when(io.reuse.fire) {
    when(reuseFrameMismatch) {
      abort(StreamStatus.ProtocolViolation)
    }.elsewhen(io.reuse.bits.encode) {
      stateReg := sStartTree
    }.otherwise {
      stateReg := sIdle
      completeValidReg := true.B
      completeFrameIdReg := descriptorReg.frameId
    }
  }

  when(stateReg === sStartTree && traversal.io.descriptor.fire) {
    stateReg := sTree
  }
  when(io.tree.fire && io.tree.bits.frameEnd) {
    stateReg := sStartPrefix
  }
  when(stateReg === sStartPrefix && prefix.io.descriptor.fire) {
    stateReg := sPrefix
  }
  when(io.bits.fire && io.bits.bits.frameEnd) {
    stateReg := sIdle
    completeValidReg := true.B
    completeFrameIdReg := descriptorReg.frameId
  }

  // The counter may have accepted histogram and codebook requests
  // independently. Its error pulse precedes completion of any required peer
  // drain, so retain store ownership and route responses until busy clears.
  when(counterError) {
    pendingErrorBitsReg := counter.io.error.bits
    stateReg := sDrainEntropy
  }
  when(stateReg === sDrainEntropy && !counter.io.busy) {
    abort(pendingErrorBitsReg)
  }

  // Traversal has at most one response and reports an error only after that
  // response is consumed. The prefix client likewise drains an accepted
  // codebook response before exposing its error.
  when(traversalError) {
    abort(traversal.io.error.bits)
  }
  when(prefixError) {
    abort(prefix.io.error.bits)
  }
}

object EmitSparseHuffmanArtifactPhaseScheduler4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanArtifactPhaseScheduler(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      validateTreeTraversal = false,
      validateCodebook = false
    ),
    Array(
      "--target-dir",
      "build/sparse_huffman_artifact_phase_scheduler_4096x128"
    )
  )
}
