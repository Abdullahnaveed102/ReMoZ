/*
 * ReMoZ | coding | SparseHuffmanPrefixEncoderReadClient,
 *   SparseHuffmanTreePreorderAddressed
 *
 * Root-left-right traversal client for a retained creation-order Huffman tree.
 * - Definitions: SparseHuffmanTreePreorderAddressed,
 *   SparseHuffmanPrefixEncoderReadClient, EmitSparseHuffmanTreePreorderAddressed4096x128.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Root-left-right traversal client for a retained creation-order Huffman tree.
  *
  * The client consumes only a scalar artifact descriptor and one addressed
  * tree response at a time. Pending right children live in a synchronous
  * stack, so increasing the artifact capacity changes memory depth instead of
  * widening a frame transaction or adding a large dynamic register-vector
  * read. The store remains owned by the parent scheduler after traversal.
  *
  * `validateTraversal` detects repeated nodes and unreachable/DAG structure.
  * A composition fed exclusively by the deterministic validated builder may
  * disable that redundant bitmap while retaining descriptor, response-index,
  * marker, node-shape, depth, and completion checks.
  */
class SparseHuffmanTreePreorderAddressed(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16,
    val validateTraversal: Boolean = true
) extends Module {
  require(symbolBits >= 1 && symbolBits <= Int.MaxValue - 1)
  require(maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1)
  require(
    maxCodeEntries >= 2 &&
      maxCodeEntries <= maxFrameSymbols &&
      maxCodeEntries <= Int.MaxValue / 2
  )
  require(
    (BigInt(maxCodeEntries) - 1).bitLength <= symbolBits,
    "maxCodeEntries exceeds the unsigned symbol alphabet"
  )
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  private val MaxNodes = 2 * maxCodeEntries - 1
  private val NodeIndexBits = math.max(1, log2Ceil(MaxNodes))
  private val NodeCountBits = log2Ceil(MaxNodes + 1)
  private val StackCountBits = log2Ceil(maxCodeEntries + 1)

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
    val treeRead = Decoupled(UInt(NodeIndexBits.W))
    val treeIn = Flipped(Decoupled(
      new HuffmanTreeNodeBeat(symbolBits, maxCodeEntries)
    ))
    val out = Decoupled(
      new HuffmanTreePreorderBeat(symbolBits, maxCodeEntries)
    )
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val Seq(
    sIdle,
    sIssue,
    sWait,
    sOutput,
    sPopIssue,
    sPopWait
  ) = Enum(6)
  private val stateReg = RegInit(sIdle)
  private val nodeCountReg = Reg(UInt(NodeCountBits.W))
  private val sourceIndexReg = Reg(UInt(NodeIndexBits.W))
  private val visitIndexReg = RegInit(0.U(NodeCountBits.W))
  private val stackDepthReg = RegInit(0.U(StackCountBits.W))
  private val nodeReg = Reg(new HuffmanTreeNode(
    symbolBits, maxCodeEntries
  ))
  private val stack = SyncReadMem(maxCodeEntries, UInt(NodeIndexBits.W))
  private val visitedReg = if (validateTraversal) {
    Some(RegInit(VecInit(Seq.fill(MaxNodes)(false.B))))
  } else {
    None
  }
  private val errorValidReg = RegInit(false.B)
  private val errorBitsReg = RegInit(StreamStatus.InternalError)

  private val expectedNodeCount =
    (io.descriptor.bits.entryCount << 1) - 1.U
  private val descriptorInvalid =
    io.descriptor.bits.symbolCount === 0.U ||
      io.descriptor.bits.symbolCount > maxFrameSymbols.U ||
      io.descriptor.bits.entryCount === 0.U ||
      io.descriptor.bits.entryCount > maxCodeEntries.U ||
      io.descriptor.bits.entryCount > io.descriptor.bits.symbolCount ||
      io.descriptor.bits.nodeCount =/= expectedNodeCount ||
      io.descriptor.bits.rootIndex.pad(NodeCountBits) + 1.U =/=
        io.descriptor.bits.nodeCount ||
      io.descriptor.bits.stateNum === 0.U ||
      io.descriptor.bits.stateNum >
        ((BigInt(1) << symbolBits) + 1).U

  io.descriptor.ready := stateReg === sIdle
  io.treeRead.valid := stateReg === sIssue
  io.treeRead.bits := sourceIndexReg
  io.treeIn.ready := stateReg === sWait

  private val responseNode = io.treeIn.bits.node
  private val responseLeafValid =
    responseNode.terminal && !responseNode.leftValid &&
      !responseNode.rightValid
  private val responseInternalValid =
    !responseNode.terminal && responseNode.symbol === 0.U &&
      responseNode.leftValid && responseNode.rightValid &&
      responseNode.leftIndex =/= responseNode.rightIndex &&
      responseNode.leftIndex < sourceIndexReg &&
      responseNode.rightIndex < sourceIndexReg
  private val responseShapeValid =
    Mux(responseNode.terminal, responseLeafValid, responseInternalValid)
  private val repeatedSource = visitedReg.map { visited =>
    visited(sourceIndexReg)
  }.getOrElse(false.B)
  private val responseInvalid =
    io.treeIn.bits.index =/= sourceIndexReg ||
      io.treeIn.bits.frameStart =/= (sourceIndexReg === 0.U) ||
      io.treeIn.bits.frameEnd =/=
        (sourceIndexReg.pad(NodeCountBits) + 1.U === nodeCountReg) ||
      !responseShapeValid || repeatedSource

  private val visitNext = visitIndexReg + 1.U
  private val outputLast = visitNext === nodeCountReg
  private val stackEmpty = stackDepthReg === 0.U
  private val stackFull = stackDepthReg === maxCodeEntries.U
  private val transitionInvalid =
    (outputLast && (!nodeReg.terminal || !stackEmpty)) ||
      (!outputLast && nodeReg.terminal && stackEmpty) ||
      (!outputLast && !nodeReg.terminal && stackFull)

  io.out.valid := stateReg === sOutput && !transitionInvalid
  io.out.bits.visitIndex := visitIndexReg(NodeIndexBits - 1, 0)
  io.out.bits.sourceIndex := sourceIndexReg
  io.out.bits.node := nodeReg
  io.out.bits.frameStart := visitIndexReg === 0.U
  io.out.bits.frameEnd := outputLast
  io.error.valid := errorValidReg
  io.error.bits := errorBitsReg
  io.busy := stateReg =/= sIdle
  errorValidReg := false.B

  private def abort(status: StreamStatus.Type): Unit = {
    stateReg := sIdle
    visitIndexReg := 0.U
    stackDepthReg := 0.U
    errorValidReg := true.B
    errorBitsReg := status
  }

  when(io.descriptor.fire) {
    when(descriptorInvalid) {
      abort(StreamStatus.UnsupportedConfig)
    }.otherwise {
      nodeCountReg := io.descriptor.bits.nodeCount
      sourceIndexReg := io.descriptor.bits.rootIndex
      visitIndexReg := 0.U
      stackDepthReg := 0.U
      visitedReg.foreach { visited =>
        for (index <- 0 until MaxNodes) {
          visited(index) := false.B
        }
      }
      stateReg := sIssue
    }
  }

  when(io.treeRead.fire) {
    stateReg := sWait
  }

  when(io.treeIn.fire) {
    when(responseInvalid) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      nodeReg := responseNode
      visitedReg.foreach { visited =>
        visited(sourceIndexReg) := true.B
      }
      stateReg := sOutput
    }
  }

  when(stateReg === sOutput && transitionInvalid) {
    abort(StreamStatus.ProtocolViolation)
  }

  when(io.out.fire) {
    visitIndexReg := visitNext
    when(outputLast) {
      stateReg := sIdle
      visitIndexReg := 0.U
      stackDepthReg := 0.U
    }.elsewhen(nodeReg.terminal) {
      stateReg := sPopIssue
    }.otherwise {
      stack.write(stackDepthReg, nodeReg.rightIndex)
      stackDepthReg := stackDepthReg + 1.U
      sourceIndexReg := nodeReg.leftIndex
      stateReg := sIssue
    }
  }

  private val popAddress = stackDepthReg - 1.U
  private val poppedSource =
    stack.read(popAddress, stateReg === sPopIssue)
  when(stateReg === sPopIssue) {
    stackDepthReg := popAddress
    stateReg := sPopWait
  }
  when(stateReg === sPopWait) {
    sourceIndexReg := poppedSource
    stateReg := sIssue
  }
}

/**
  * Loads a retained ordered codebook through addressed reads, then delegates
  * exact MSB-first symbol encoding to [[HuffmanPrefixEncoderAddressed]].
  *
  * This client removes the frame-wide codebook transaction from a composed
  * pipeline. The local symbol-addressed table is retained intentionally: it
  * gives one bounded lookup per source symbol instead of rescanning a sorted
  * artifact memory for every occurrence. Store release remains a parent-
  * scheduler responsibility so tree and entropy consumers may share it.
  */
class SparseHuffmanPrefixEncoderReadClient(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16,
    val validateCodebook: Boolean = false
) extends Module {
  require(symbolBits >= 1 && symbolBits <= 8)
  require(maxFrameSymbols >= 1)
  require(maxFrameSymbols <= Int.MaxValue - 1,
    "maxFrameSymbols exceeds the safe RTL +1 counter range")
  require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSymbols)
  require(maxCodeEntries <= (1 << symbolBits))
  require(maxCodeBits >= 1)
  require(maxCodeBits <= Int.MaxValue - 1,
    "maxCodeBits exceeds the safe RTL +1 counter range")
  require(
    BigInt(1) + BigInt(maxCodeBits).bitLength + BigInt(maxCodeBits) <=
      Int.MaxValue,
    "addressed code-table payload width exceeds the supported Int range"
  )
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  private val MaxNodes = 2 * maxCodeEntries - 1
  private val EntryAddressBits = math.max(1, log2Ceil(maxCodeEntries))
  private val EntryCountBits = log2Ceil(maxCodeEntries + 1)
  private val NodeCountBits = log2Ceil(MaxNodes + 1)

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
    val codebookRead = Decoupled(UInt(EntryAddressBits.W))
    val codebookIn = Flipped(Decoupled(
      new HuffmanCodebookEntryBeat(
        symbolBits, maxCodeEntries, maxCodeBits
      )
    ))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new EntropyBitBeat)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildReg
  private val child = withReset(childReset) {
    Module(new HuffmanPrefixEncoderAddressed(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits,
      validateCodebook
    ))
  }

  private val activeReg = RegInit(false.B)
  private val loadCompleteReg = RegInit(false.B)
  private val requestOutstandingReg = RegInit(false.B)
  private val entryIndexReg = RegInit(0.U(EntryAddressBits.W))
  private val entryCountReg = Reg(UInt(EntryCountBits.W))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)
  private val responseBeatReg = Reg(new HuffmanCodebookEntryBeat(
    symbolBits, maxCodeEntries, maxCodeBits
  ))
  private val drainResponseReg = RegInit(false.B)
  private val drainErrorStatusReg = RegInit(StreamStatus.InternalError)
  private val errorBlocksDescriptorReg = RegInit(false.B)
  private val responseBeatValidReg = RegInit(false.B)

  private val expectedNodeCount =
    (io.descriptor.bits.entryCount << 1) - 1.U
  private val descriptorInvalid =
    io.descriptor.bits.symbolCount === 0.U ||
      io.descriptor.bits.symbolCount > maxFrameSymbols.U ||
      io.descriptor.bits.entryCount === 0.U ||
      io.descriptor.bits.entryCount > maxCodeEntries.U ||
      io.descriptor.bits.entryCount > io.descriptor.bits.symbolCount ||
      io.descriptor.bits.nodeCount =/= expectedNodeCount ||
      io.descriptor.bits.rootIndex.pad(NodeCountBits) + 1.U =/=
        io.descriptor.bits.nodeCount

  private val descriptorAdmissionOpen =
    !activeReg && !drainResponseReg && !errorBlocksDescriptorReg
  child.io.cfg.valid := io.descriptor.valid && descriptorAdmissionOpen &&
    !descriptorInvalid
  child.io.cfg.bits.frameId := io.descriptor.bits.frameId
  child.io.cfg.bits.symbolCount := io.descriptor.bits.symbolCount
  child.io.cfg.bits.entryCount := io.descriptor.bits.entryCount
  io.descriptor.ready := descriptorAdmissionOpen &&
    Mux(
      io.descriptor.valid && descriptorInvalid,
      true.B,
      child.io.cfg.ready
    )

  io.codebookRead.valid :=
    activeReg && !loadCompleteReg && !requestOutstandingReg &&
      !responseBeatValidReg
  io.codebookRead.bits := entryIndexReg
  when(io.codebookRead.fire) {
    requestOutstandingReg := true.B
  }

  // A synchronous store responds only after this registered boundary; this
  // also breaks a store-ready/request/response-ready combinational path.
  private val expectedResponse = requestOutstandingReg
  private val expectedStart = entryIndexReg === 0.U
  private val expectedEnd =
    entryIndexReg +& 1.U === entryCountReg
  private val responseInvalid =
    !expectedResponse ||
      io.codebookIn.bits.index =/= entryIndexReg ||
      io.codebookIn.bits.frameStart =/= expectedStart ||
      io.codebookIn.bits.frameEnd =/= expectedEnd
  child.io.entry.valid := responseBeatValidReg
  child.io.entry.bits := responseBeatReg
  io.codebookIn.ready := Mux(
    drainResponseReg,
    true.B,
    activeReg && !loadCompleteReg && !responseBeatValidReg
  )
  private val drainResponse = drainResponseReg && io.codebookIn.fire
  private val responseError =
    !drainResponseReg && io.codebookIn.fire && responseInvalid

  child.io.in.valid := io.in.valid && activeReg && loadCompleteReg
  child.io.in.bits := io.in.bits
  io.in.ready := activeReg && loadCompleteReg && child.io.in.ready
  io.out.valid := child.io.out.valid
  io.out.bits := child.io.out.bits
  child.io.out.ready := io.out.ready

  private val descriptorError =
    io.descriptor.fire && descriptorInvalid
  private val childError = child.io.error.valid
  private val actionableChildError = childError && !drainResponseReg
  private val childErrorNeedsDrain = actionableChildError &&
    (requestOutstandingReg || io.codebookRead.fire) &&
    !io.codebookIn.fire
  private val immediateChildError =
    actionableChildError && !childErrorNeedsDrain
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := activeReg || drainResponseReg
  abortChildReg := false.B
  errorValidReg := false.B
  errorBlocksDescriptorReg := false.B

  when(descriptorError || responseError || immediateChildError ||
      drainResponse) {
    errorValidReg := true.B
    errorStatusReg := Mux(
      drainResponse,
      drainErrorStatusReg,
      Mux(
        descriptorError,
        StreamStatus.UnsupportedConfig,
        Mux(
          responseError,
          StreamStatus.ProtocolViolation,
          child.io.error.bits
        )
      )
    )
    errorBlocksDescriptorReg := !descriptorError
  }
  when(drainResponse) {
    // Reassert reset during the eventual error pulse so recovery follows the
    // same externally visible boundary as an immediate child fault.
    abortChildReg := true.B
  }

  when(io.descriptor.fire && !descriptorInvalid) {
    activeReg := true.B
    loadCompleteReg := false.B
    requestOutstandingReg := false.B
    drainResponseReg := false.B
    responseBeatValidReg := false.B
    entryIndexReg := 0.U
    entryCountReg := io.descriptor.bits.entryCount
  }

  when(io.codebookIn.fire && !drainResponseReg && !responseInvalid) {
    requestOutstandingReg := false.B
    responseBeatReg := io.codebookIn.bits
    responseBeatValidReg := true.B
  }

  when(drainResponse) {
    drainResponseReg := false.B
    requestOutstandingReg := false.B
    responseBeatValidReg := false.B
  }

  when(child.io.entry.fire) {
    responseBeatValidReg := false.B
    when(expectedEnd) {
      loadCompleteReg := true.B
    }.otherwise {
      entryIndexReg := entryIndexReg + 1.U
    }
  }

  when(io.out.fire && io.out.bits.frameEnd) {
    activeReg := false.B
    loadCompleteReg := false.B
    requestOutstandingReg := false.B
    responseBeatValidReg := false.B
    entryIndexReg := 0.U
  }

  when(responseError || actionableChildError) {
    abortChildReg := true.B
    activeReg := false.B
    loadCompleteReg := false.B
    requestOutstandingReg := false.B
    responseBeatValidReg := false.B
    entryIndexReg := 0.U
    drainResponseReg := childErrorNeedsDrain
    when(childErrorNeedsDrain) {
      drainErrorStatusReg := child.io.error.bits
    }
  }
}

object EmitSparseHuffmanTreePreorderAddressed4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanTreePreorderAddressed(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      metadataBits = 32,
      validateTraversal = false
    ),
    Array(
      "--target-dir",
      "build/sparse_huffman_tree_preorder_addressed_4096x128"
    )
  )
}

object EmitSparseHuffmanPrefixEncoderReadClient4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanPrefixEncoderReadClient(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32,
      validateCodebook = false
    ),
    Array(
      "--target-dir",
      "build/sparse_huffman_prefix_encoder_read_client_4096x128"
    )
  )
}
