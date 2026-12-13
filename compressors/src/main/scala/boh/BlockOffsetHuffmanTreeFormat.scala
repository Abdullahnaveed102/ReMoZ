/*
 * ReMoZ | boh | BlockOffsetHuffmanTreeFormat
 *
 * Narrow command for parsing one BOH1 compact preorder tree section.
 * - Methods: resetValidationTraversal, fail.
 */

package modularhwcomp.formats.blockoffsethuffman

import chisel3._
import chisel3.experimental.{ChiselAnnotation, annotate}
import chisel3.util._
import firrtl.AttributeAnnotation
import modularhwcomp.protocol._

/** Narrow command for parsing one BOH1 compact preorder tree section. */
class BlockOffsetHuffmanTreeParseConfig(
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 256)
  require(frameIdBits >= 1)

  private val maxTreeBytes =
    2 * maxCodeEntries - 1 + 4 * maxCodeEntries

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val leafCount = UInt(log2Ceil(maxCodeEntries + 1).W)
  val treeBytes = UInt(log2Ceil(maxTreeBytes + 1).W)
}

/**
  * Serializes a generic creation-order Huffman tree as BOH1 preorder bytes.
  *
  * Each internal node is byte `0`; each leaf is byte `1` followed by its
  * absolute symbol in little-endian sample width. The serializer first checks
  * active-node shape, leaf uniqueness, and complete root reachability, so a
  * malformed record never leaks a partial byte frame. Validation is iterative
  * to avoid a quadratic combinational timing cone.
  */
class BlockOffsetHuffmanTreeSerializer(
    val sampleBits: Int = 16,
    val maxFrameSymbols: Int = 4096,
    val maxCodeEntries: Int = 128,
    val frameIdBits: Int = 16,
    val validateLeafUniqueness: Boolean = true,
    val validateInput: Boolean = true,
    val symbolBits: Int = 0
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(symbolBits == 0 || (symbolBits >= 1 && symbolBits <= sampleBits))
  require(maxFrameSymbols >= 1 && maxFrameSymbols <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 256)
  require(frameIdBits >= 1)

  private val SampleBytes = sampleBits / 8
  private val SymbolBits = if (symbolBits == 0) sampleBits else symbolBits
  private val MaxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val NodeIndexBits = math.max(1, log2Ceil(MaxNodes))
  private val NodeCountBits = log2Ceil(MaxNodes + 1)
  private val StackCountBits = log2Ceil(MaxNodes + 2)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new HuffmanTreeRecord(
      SymbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits
    )))
    val out = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val Seq(
    sIdle,
    sValidateNode,
    sValidatePair,
    sValidateTraversal,
    sEmitLoadNode,
    sEmitTag,
    sEmitSymbol,
    sEmitPop,
    sEmitPopWait
  ) = Enum(9)
  val stateReg = RegInit(sIdle)

  val treeReg = Reg(new HuffmanTreeRecord(
    SymbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits
  ))
  val validateIndexReg = RegInit(0.U(NodeCountBits.W))
  val pairOuterReg = RegInit(0.U(NodeCountBits.W))
  val pairInnerReg = RegInit(1.U(NodeCountBits.W))
  // Validation retains the general bounded traversal stack. Emission only
  // needs pending right children: an internal node pushes its right child and
  // immediately visits its left child. Keeping that stack in a synchronous
  // memory removes the former 256-way register-vector pop mux from the
  // serializer's critical path.
  val validationStack = Reg(Vec(MaxNodes + 1, UInt(NodeIndexBits.W)))
  val validationStackDepthReg = RegInit(0.U(StackCountBits.W))
  private val EmitStackCountBits = log2Ceil(maxCodeEntries + 1)
  val emitStack = SyncReadMem(maxCodeEntries, UInt(NodeIndexBits.W))
  val emitStackDepthReg = RegInit(0.U(EmitStackCountBits.W))
  val visitedReg = RegInit(VecInit(Seq.fill(MaxNodes)(false.B)))
  val visitCountReg = RegInit(0.U(NodeCountBits.W))
  val currentSourceReg = RegInit(0.U(NodeIndexBits.W))
  val currentNodeReg = Reg(new HuffmanTreeNode(SymbolBits, maxCodeEntries))
  val symbolByteReg = RegInit(0.U(log2Ceil(SampleBytes + 1).W))
  val errorValidReg = RegInit(false.B)

  val incomingLeafCount =
    (io.in.bits.nodeCount +& 1.U) >> 1
  val incomingBasicValid =
    io.in.bits.nodeCount =/= 0.U &&
      io.in.bits.nodeCount <= MaxNodes.U && io.in.bits.nodeCount(0) &&
      incomingLeafCount =/= 0.U &&
      incomingLeafCount <= maxCodeEntries.U &&
      io.in.bits.rootIndex === io.in.bits.nodeCount - 1.U &&
      io.in.bits.symbolCount =/= 0.U &&
      io.in.bits.symbolCount <= maxFrameSymbols.U

  val leafCount = (treeReg.nodeCount +& 1.U) >> 1
  val validationNode = treeReg.nodes(validateIndexReg)
  val validationIsLeaf = validateIndexReg < leafCount
  val validationShapeValid = Mux(
    validationIsLeaf,
    validationNode.terminal && !validationNode.leftValid &&
      !validationNode.rightValid,
    !validationNode.terminal && validationNode.symbol === 0.U &&
      validationNode.leftValid && validationNode.rightValid &&
      validationNode.leftIndex < validateIndexReg &&
      validationNode.rightIndex < validateIndexReg &&
      validationNode.leftIndex =/= validationNode.rightIndex
  )

  io.in.ready := stateReg === sIdle
  io.out.valid := stateReg === sEmitTag || stateReg === sEmitSymbol
  io.out.bits.data := Mux(
    stateReg === sEmitTag,
    currentNodeReg.terminal.asUInt,
    (currentNodeReg.symbol.pad(sampleBits) >>
      (symbolByteReg << 3))(7, 0)
  )
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart :=
    stateReg === sEmitTag && visitCountReg === 0.U
  io.out.bits.frameEnd :=
    stateReg === sEmitSymbol &&
      symbolByteReg === (SampleBytes - 1).U &&
      visitCountReg === treeReg.nodeCount && emitStackDepthReg === 0.U
  io.done := io.out.fire && io.out.bits.frameEnd
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  def resetValidationTraversal(): Unit = {
    validationStack(0) := treeReg.rootIndex
    validationStackDepthReg := 1.U
    visitCountReg := 0.U
    for (index <- 0 until MaxNodes) {
      visitedReg(index) := false.B
    }
  }

  def fail(): Unit = {
    stateReg := sIdle
    validationStackDepthReg := 0.U
    emitStackDepthReg := 0.U
    errorValidReg := true.B
  }

  when(io.in.fire) {
    when(incomingBasicValid) {
      treeReg := io.in.bits
      if (validateInput) {
        validateIndexReg := 0.U
        pairOuterReg := 0.U
        pairInnerReg := 1.U
        stateReg := sValidateNode
      } else {
        // The BOH1 compressor receives this record only from the iteratively
        // validated deterministic builder. Start emission from the registered
        // root without rebuilding the same shape/reachability proof.
        currentSourceReg := io.in.bits.rootIndex
        emitStackDepthReg := 0.U
        visitCountReg := 0.U
        stateReg := sEmitLoadNode
      }
    }.otherwise {
      errorValidReg := true.B
    }
  }

  when(validateInput.B && stateReg === sValidateNode) {
    when(!validationShapeValid) {
      fail()
    }.elsewhen(validateIndexReg === treeReg.nodeCount - 1.U) {
      when(validateLeafUniqueness.B && leafCount > 1.U) {
        pairOuterReg := 0.U
        pairInnerReg := 1.U
        stateReg := sValidatePair
      }.otherwise {
        resetValidationTraversal()
        stateReg := sValidateTraversal
      }
    }.otherwise {
      validateIndexReg := validateIndexReg + 1.U
    }
  }

  when(validateInput.B && stateReg === sValidatePair) {
    when(treeReg.nodes(pairOuterReg).symbol ===
        treeReg.nodes(pairInnerReg).symbol) {
      fail()
    }.elsewhen(pairInnerReg + 1.U === leafCount) {
      when(pairOuterReg + 2.U >= leafCount) {
        resetValidationTraversal()
        stateReg := sValidateTraversal
      }.otherwise {
        pairOuterReg := pairOuterReg + 1.U
        pairInnerReg := pairOuterReg + 2.U
      }
    }.otherwise {
      pairInnerReg := pairInnerReg + 1.U
    }
  }

  when(validateInput.B && stateReg === sValidateTraversal) {
    when(validationStackDepthReg === 0.U) {
      when(visitCountReg === treeReg.nodeCount) {
        currentSourceReg := treeReg.rootIndex
        emitStackDepthReg := 0.U
        visitCountReg := 0.U
        stateReg := sEmitLoadNode
      }.otherwise {
        fail()
      }
    }.otherwise {
      val popIndex = validationStackDepthReg - 1.U
      val sourceIndex = validationStack(popIndex)
      val sourceNode = treeReg.nodes(sourceIndex)
      when(sourceIndex >= treeReg.nodeCount || visitedReg(sourceIndex)) {
        fail()
      }.otherwise {
        visitedReg(sourceIndex) := true.B
        visitCountReg := visitCountReg + 1.U
        when(sourceNode.terminal) {
          validationStackDepthReg := popIndex
        }.otherwise {
          validationStack(popIndex) := sourceNode.rightIndex
          validationStack(popIndex + 1.U) := sourceNode.leftIndex
          validationStackDepthReg := validationStackDepthReg + 1.U
        }
      }
    }
  }

  // Register the selected tree node before it drives byte output and traversal
  // control. This separates the tree-record selection mux from the stream
  // interface and makes backpressure independent of the large tree record.
  when(stateReg === sEmitLoadNode) {
    currentNodeReg := treeReg.nodes(currentSourceReg)
    stateReg := sEmitTag
  }

  when(stateReg === sEmitTag && io.out.fire) {
    visitCountReg := visitCountReg + 1.U
    when(currentNodeReg.terminal) {
      symbolByteReg := 0.U
      stateReg := sEmitSymbol
    }.otherwise {
      emitStack.write(emitStackDepthReg, currentNodeReg.rightIndex)
      emitStackDepthReg := emitStackDepthReg + 1.U
      currentSourceReg := currentNodeReg.leftIndex
      stateReg := sEmitLoadNode
    }
  }

  when(stateReg === sEmitSymbol && io.out.fire) {
    when(io.out.bits.frameEnd) {
      stateReg := sIdle
      emitStackDepthReg := 0.U
    }.elsewhen(symbolByteReg === (SampleBytes - 1).U) {
      stateReg := sEmitPop
    }.otherwise {
      symbolByteReg := symbolByteReg + 1.U
    }
  }

  // Synchronous stack reads take one cycle. The explicit wait and node-load
  // states are a deliberate latency-for-frequency tradeoff at a frame-local
  // serialization stage; they do not alter byte order or stream framing.
  val emitPopIndex = emitStackDepthReg - 1.U
  val emitStackReadData =
    emitStack.read(emitPopIndex, stateReg === sEmitPop)

  when(stateReg === sEmitPop) {
    emitStackDepthReg := emitPopIndex
    stateReg := sEmitPopWait
  }

  when(stateReg === sEmitPopWait) {
    currentSourceReg := emitStackReadData
    stateReg := sEmitLoadNode
  }
}

/**
  * Validating streamed parser for the BOH1 compact preorder tree.
  *
  * Tags build forward-only child links with a bounded depth stack. Leaf
  * symbols are checked iteratively for uniqueness and the full tree is held
  * until topology, declared byte count, leaf count, and depth all agree. The
  * validated preorder nodes then feed the generic MSB-first Huffman decoder.
  */
class BlockOffsetHuffmanTreeParser(
    val sampleBits: Int = 16,
    val maxFrameSymbols: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 32,
    val frameIdBits: Int = 16,
    val symbolBits: Int = 0
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(symbolBits == 0 || (symbolBits >= 1 && symbolBits <= sampleBits))
  require(maxFrameSymbols >= 1 && maxFrameSymbols <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 256)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)
  require(frameIdBits >= 1)

  private val SampleBytes = sampleBits / 8
  private val SymbolBits = if (symbolBits == 0) sampleBits else symbolBits
  private val MaxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val MaxTreeBytes = MaxNodes + maxCodeEntries * SampleBytes
  private val NodeIndexBits = math.max(1, log2Ceil(MaxNodes))
  private val NodeCountBits = log2Ceil(MaxNodes + 1)
  private val LeafCountBits = log2Ceil(maxCodeEntries + 1)
  private val TreeByteCountBits = log2Ceil(MaxTreeBytes + 1)
  private val StackCountBits = log2Ceil(maxCodeBits + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockOffsetHuffmanTreeParseConfig(
      maxFrameSymbols, maxCodeEntries, frameIdBits
    )))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val info = Decoupled(new HuffmanTreeFrameInfo(
      maxFrameSymbols, MaxNodes, frameIdBits
    ))
    val node = Decoupled(new HuffmanDecodeNode(SymbolBits, MaxNodes))
    val error = Valid(StreamStatus())
  })

  val Seq(
    sIdle,
    sTag,
    sLinkParent,
    sFinalizeTag,
    sLeafSymbol,
    sDuplicateLoad,
    sDuplicateCapture,
    sDuplicateCheck,
    sClose,
    sPublishInfo,
    sReplayLoad,
    sReplayCapture
  ) = Enum(12)
  val stateReg = RegInit(sIdle)

  val frameIdReg = Reg(UInt(frameIdBits.W))
  val symbolCountReg = Reg(UInt(log2Ceil(maxFrameSymbols + 1).W))
  val expectedLeafCountReg = Reg(UInt(LeafCountBits.W))
  val expectedNodeCountReg = Reg(UInt(NodeCountBits.W))
  val treeBytesReg = Reg(UInt(TreeByteCountBits.W))
  val byteCountReg = RegInit(0.U(TreeByteCountBits.W))
  val nodeCountReg = RegInit(0.U(NodeCountBits.W))
  val leafCountReg = RegInit(0.U(LeafCountBits.W))
  val openSlotsReg = RegInit(0.U(NodeCountBits.W))

  // Store the potentially 511-node tree in four narrow addressed memories.
  // Register-vector storage creates a large dynamic-write/replay mux whose
  // routing dominated complete inverse timing. Synchronous addressed storage
  // keeps the public stream contract unchanged while making
  // storage cost and latency predictable.
  private val MemoryDepth = math.max(2, MaxNodes)
  private val terminalMemory = SyncReadMem(MemoryDepth, Bool())
  private val leftMemory = SyncReadMem(MemoryDepth, UInt(NodeIndexBits.W))
  private val rightMemory = SyncReadMem(MemoryDepth, UInt(NodeIndexBits.W))
  private val symbolMemory = SyncReadMem(MemoryDepth, UInt(SymbolBits.W))

  annotate(new ChiselAnnotation {
    override def toFirrtl = AttributeAnnotation(
      terminalMemory.toTarget, "ram_style = \"block\"")
  })
  annotate(new ChiselAnnotation {
    override def toFirrtl = AttributeAnnotation(
      leftMemory.toTarget, "ram_style = \"block\"")
  })
  annotate(new ChiselAnnotation {
    override def toFirrtl = AttributeAnnotation(
      rightMemory.toTarget, "ram_style = \"block\"")
  })
  annotate(new ChiselAnnotation {
    override def toFirrtl = AttributeAnnotation(
      symbolMemory.toTarget, "ram_style = \"block\"")
  })

  private val memoryReadEnable = WireDefault(false.B)
  private val memoryReadAddress = WireDefault(0.U(NodeIndexBits.W))
  private val terminalMemoryRead =
    terminalMemory.read(memoryReadAddress, memoryReadEnable)
  private val leftMemoryRead =
    leftMemory.read(memoryReadAddress, memoryReadEnable)
  private val rightMemoryRead =
    rightMemory.read(memoryReadAddress, memoryReadEnable)
  private val symbolMemoryRead =
    symbolMemory.read(memoryReadAddress, memoryReadEnable)

  private val terminalWriteEnable = WireDefault(false.B)
  private val terminalWriteAddress = WireDefault(0.U(NodeIndexBits.W))
  private val terminalWriteData = WireDefault(false.B)
  private val leftWriteEnable = WireDefault(false.B)
  private val leftWriteAddress = WireDefault(0.U(NodeIndexBits.W))
  private val leftWriteData = WireDefault(0.U(NodeIndexBits.W))
  private val rightWriteEnable = WireDefault(false.B)
  private val rightWriteAddress = WireDefault(0.U(NodeIndexBits.W))
  private val rightWriteData = WireDefault(0.U(NodeIndexBits.W))
  private val symbolWriteEnable = WireDefault(false.B)
  private val symbolWriteAddress = WireDefault(0.U(NodeIndexBits.W))
  private val symbolWriteData = WireDefault(0.U(SymbolBits.W))

  when(terminalWriteEnable) {
    terminalMemory.write(terminalWriteAddress, terminalWriteData)
  }
  when(leftWriteEnable) {
    leftMemory.write(leftWriteAddress, leftWriteData)
  }
  when(rightWriteEnable) {
    rightMemory.write(rightWriteAddress, rightWriteData)
  }
  when(symbolWriteEnable) {
    symbolMemory.write(symbolWriteAddress, symbolWriteData)
  }

  val stackNodeReg = Reg(Vec(maxCodeBits, UInt(NodeIndexBits.W)))
  val stackChildrenReg = Reg(Vec(maxCodeBits, UInt(2.W)))
  val stackDepthReg = RegInit(0.U(StackCountBits.W))

  val currentNodeReg = RegInit(0.U(NodeIndexBits.W))
  val pendingTagLeafReg = RegInit(false.B)
  val pendingNewIndexReg = RegInit(0.U(NodeIndexBits.W))
  val pendingHasParentReg = RegInit(false.B)
  val pendingParentStackIndexReg = RegInit(0.U(StackCountBits.W))
  val pendingParentNodeReg = RegInit(0.U(NodeIndexBits.W))
  val pendingParentChildrenReg = RegInit(0.U(2.W))
  val symbolByteReg = RegInit(0.U(log2Ceil(SampleBytes + 1).W))
  val symbolAssembleReg = RegInit(0.U(SymbolBits.W))
  val duplicateIndexReg = RegInit(0.U(NodeCountBits.W))
  val duplicateTerminalReg = RegInit(false.B)
  val duplicateSymbolReg = RegInit(0.U(SymbolBits.W))
  val duplicateTargetSymbolReg = RegInit(0.U(SymbolBits.W))
  val replayIndexReg = RegInit(0.U(NodeIndexBits.W))
  val errorValidReg = RegInit(false.B)

  val cfgLeafWide = io.cfg.bits.leafCount.pad(NodeCountBits)
  val cfgExpectedNodes = (cfgLeafWide << 1) - 1.U
  val cfgExpectedBytes =
    cfgExpectedNodes + cfgLeafWide * SampleBytes.U
  val cfgMalformed =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U ||
      io.cfg.bits.leafCount === 0.U ||
      io.cfg.bits.leafCount > maxCodeEntries.U ||
      cfgExpectedNodes > MaxNodes.U ||
      io.cfg.bits.treeBytes > MaxTreeBytes.U ||
      io.cfg.bits.treeBytes =/= cfgExpectedBytes

  val acceptingByte = stateReg === sTag || stateReg === sLeafSymbol
  val isFinalInputByte = byteCountReg + 1.U === treeBytesReg
  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (byteCountReg === 0.U) ||
      io.in.bits.frameEnd =/= isFinalInputByte

  io.cfg.ready := stateReg === sIdle
  io.in.ready := acceptingByte
  io.info.valid := stateReg === sPublishInfo
  io.info.bits.frameId := frameIdReg
  io.info.bits.symbolCount := symbolCountReg
  io.info.bits.nodeCount := expectedNodeCountReg
  io.node.valid := stateReg === sReplayCapture
  io.node.bits.index := replayIndexReg
  io.node.bits.terminal := terminalMemoryRead
  io.node.bits.left := leftMemoryRead
  io.node.bits.right := rightMemoryRead
  io.node.bits.symbol := symbolMemoryRead
  io.node.bits.frameStart := replayIndexReg === 0.U
  io.node.bits.frameEnd := replayIndexReg === expectedNodeCountReg - 1.U
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  def fail(): Unit = {
    stateReg := sIdle
    byteCountReg := 0.U
    nodeCountReg := 0.U
    leafCountReg := 0.U
    stackDepthReg := 0.U
    openSlotsReg := 0.U
    errorValidReg := true.B
  }

  when(io.cfg.fire) {
    when(cfgMalformed) {
      errorValidReg := true.B
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      symbolCountReg := io.cfg.bits.symbolCount
      expectedLeafCountReg := io.cfg.bits.leafCount
      expectedNodeCountReg := cfgExpectedNodes
      treeBytesReg := io.cfg.bits.treeBytes
      byteCountReg := 0.U
      nodeCountReg := 0.U
      leafCountReg := 0.U
      openSlotsReg := 1.U
      stackDepthReg := 0.U
      stateReg := sTag
    }
  }

  val inputByte = io.in.bits.data(7, 0)
  val tagIsLeaf = inputByte === 1.U
  val symbolPaddingMalformed = if (SymbolBits == SampleBytes * 8) {
    false.B
  } else {
    val bytePaddingInvalid = MuxLookup(
      symbolByteReg,
      false.B,
      (0 until SampleBytes).map { byteIndex =>
        val remainingBits = SymbolBits - 8 * byteIndex
        val invalid =
          if (remainingBits >= 8) false.B
          else if (remainingBits <= 0) inputByte.orR
          else inputByte(7, remainingBits).orR
        byteIndex.U -> invalid
      }
    )
    stateReg === sLeafSymbol &&
      bytePaddingInvalid
  }
  val tagInvalid =
    stateReg === sTag && (
      inputByte > 1.U || nodeCountReg >= expectedNodeCountReg ||
        openSlotsReg === 0.U ||
        (nodeCountReg =/= 0.U && stackDepthReg === 0.U) ||
        (!tagIsLeaf && stackDepthReg >= maxCodeBits.U) ||
        (!tagIsLeaf && nodeCountReg + 1.U === expectedNodeCountReg) ||
        isFinalInputByte
    )

  when(io.in.fire) {
    when(markerMalformed || tagInvalid || symbolPaddingMalformed) {
      fail()
    }.otherwise {
      byteCountReg := byteCountReg + 1.U

      when(stateReg === sTag) {
        val newIndex = nodeCountReg(NodeIndexBits - 1, 0)
        val parentStackIndex = Mux(
          stackDepthReg === 0.U, 0.U, stackDepthReg - 1.U)
        terminalWriteEnable := true.B
        terminalWriteAddress := newIndex
        terminalWriteData := tagIsLeaf
        leftWriteEnable := true.B
        leftWriteAddress := newIndex
        leftWriteData := 0.U
        rightWriteEnable := true.B
        rightWriteAddress := newIndex
        rightWriteData := 0.U
        symbolWriteEnable := true.B
        symbolWriteAddress := newIndex
        symbolWriteData := 0.U
        currentNodeReg := newIndex
        nodeCountReg := nodeCountReg + 1.U
        pendingTagLeafReg := tagIsLeaf
        pendingNewIndexReg := newIndex
        pendingHasParentReg := nodeCountReg =/= 0.U
        pendingParentStackIndexReg := parentStackIndex
        pendingParentNodeReg := stackNodeReg(parentStackIndex)
        pendingParentChildrenReg := stackChildrenReg(parentStackIndex)
        stateReg := sLinkParent
      }.otherwise {
        val assembled = symbolAssembleReg |
          (inputByte << (symbolByteReg << 3))
        symbolAssembleReg := assembled
        when(symbolByteReg === (SampleBytes - 1).U) {
          symbolWriteEnable := true.B
          symbolWriteAddress := currentNodeReg
          symbolWriteData := assembled
          leafCountReg := leafCountReg + 1.U
          duplicateIndexReg := 0.U
          duplicateTargetSymbolReg := assembled
          stateReg := sDuplicateLoad
        }.otherwise {
          symbolByteReg := symbolByteReg + 1.U
        }
      }
    }
  }

  // Register the indexed parent lookup before updating the node table. The
  // following finalize state separately updates stack/open-slot state, so
  // neither a stack-depth mux nor competing dynamic writes feed a node lane.
  when(stateReg === sLinkParent) {
    when(pendingHasParentReg) {
      when(pendingParentChildrenReg === 0.U) {
        leftWriteEnable := true.B
        leftWriteAddress := pendingParentNodeReg
        leftWriteData := pendingNewIndexReg
        stackChildrenReg(pendingParentStackIndexReg) := 1.U
      }.otherwise {
        rightWriteEnable := true.B
        rightWriteAddress := pendingParentNodeReg
        rightWriteData := pendingNewIndexReg
        stackChildrenReg(pendingParentStackIndexReg) := 2.U
      }
    }
    stateReg := sFinalizeTag
  }

  when(stateReg === sFinalizeTag) {
    when(pendingTagLeafReg) {
      openSlotsReg := openSlotsReg - 1.U
      symbolByteReg := 0.U
      symbolAssembleReg := 0.U
      stateReg := sLeafSymbol
    }.otherwise {
      openSlotsReg := openSlotsReg + 1.U
      stackNodeReg(stackDepthReg) := pendingNewIndexReg
      stackChildrenReg(stackDepthReg) := 0.U
      stackDepthReg := stackDepthReg + 1.U
      stateReg := sTag
    }
  }

  // Separate the indexed leaf-table read from the comparison/control cycle.
  // This keeps exact duplicate rejection without a wide mux feeding the scan
  // index enable in the same cycle.
  when(stateReg === sDuplicateLoad) {
    when(duplicateIndexReg === currentNodeReg) {
      stateReg := sClose
    }.otherwise {
      memoryReadEnable := true.B
      memoryReadAddress := duplicateIndexReg(NodeIndexBits - 1, 0)
      stateReg := sDuplicateCapture
    }
  }

  when(stateReg === sDuplicateCapture) {
    duplicateTerminalReg := terminalMemoryRead
    duplicateSymbolReg := symbolMemoryRead
    stateReg := sDuplicateCheck
  }

  when(stateReg === sDuplicateCheck) {
    when(duplicateTerminalReg &&
        duplicateSymbolReg === duplicateTargetSymbolReg) {
      fail()
    }.otherwise {
      duplicateIndexReg := duplicateIndexReg + 1.U
      stateReg := sDuplicateLoad
    }
  }

  when(stateReg === sClose) {
    when(stackDepthReg =/= 0.U &&
        stackChildrenReg(stackDepthReg - 1.U) === 2.U) {
      stackDepthReg := stackDepthReg - 1.U
    }.elsewhen(byteCountReg === treeBytesReg) {
      val complete =
        nodeCountReg === expectedNodeCountReg &&
          leafCountReg === expectedLeafCountReg &&
          openSlotsReg === 0.U && stackDepthReg === 0.U
      when(complete) {
        stateReg := sPublishInfo
      }.otherwise {
        fail()
      }
    }.otherwise {
      stateReg := sTag
    }
  }

  // Prefetch node zero while the descriptor is offered. This retains the
  // established one-cycle descriptor-to-first-node latency despite the
  // synchronous addressed storage.
  when(stateReg === sPublishInfo) {
    memoryReadEnable := true.B
    memoryReadAddress := 0.U
  }
  when(io.info.fire) {
    replayIndexReg := 0.U
    stateReg := sReplayCapture
  }

  when(stateReg === sReplayLoad) {
    memoryReadEnable := true.B
    memoryReadAddress := replayIndexReg
    stateReg := sReplayCapture
  }

  when(io.node.fire) {
    when(replayIndexReg === expectedNodeCountReg - 1.U) {
      stateReg := sIdle
      byteCountReg := 0.U
    }.otherwise {
      replayIndexReg := replayIndexReg + 1.U
      stateReg := sReplayLoad
    }
  }
}
