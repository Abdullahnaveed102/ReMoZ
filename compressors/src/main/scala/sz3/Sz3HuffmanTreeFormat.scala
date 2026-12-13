/*
 * ReMoZ | sz3 | Sz3HuffmanTreeFormat
 *
 * Reorders the reusable creation-order Huffman tree into SZ3 preorder arrays.
 * - Definitions: Sz3HuffmanTreePreorderAdapter, Sz3HuffmanTreeSerializer,
 *   Sz3HuffmanTreeParser.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Reorders the reusable creation-order Huffman tree into SZ3 preorder arrays.
  *
  * The adapter performs a bounded depth-first traversal. It writes the right
  * child to the stack before the left child so the emitted node indices match
  * SZ3's root-left-right numbering. Leaf symbols become signed 32-bit values
  * relative to `symbolOffset`, exactly as the local C++ codec expects.
  */
class Sz3HuffmanTreePreorderAdapter(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16,
    val validateInput: Boolean = true
) extends Module {
  require(symbolBits >= 1 && symbolBits <= 31)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))
  private val stackIndexBits = math.max(1, log2Ceil(maxNodes + 2))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new HuffmanTreeRecord(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )))
    val out = Decoupled(new Sz3HuffmanTreeMetadata(
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val treeReg = Reg(new HuffmanTreeRecord(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  ))
  val outReg = Reg(new Sz3HuffmanTreeMetadata(
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  ))
  val stack = Reg(Vec(maxNodes + 1, UInt(nodeIndexBits.W)))
  val parentStack = Reg(Vec(maxNodes + 1, UInt(8.W)))
  val rightBranchStack = Reg(Vec(maxNodes + 1, Bool()))
  val hasParentStack = Reg(Vec(maxNodes + 1, Bool()))
  val stackDepthReg = RegInit(0.U(stackIndexBits.W))
  val visitCountReg = RegInit(0.U(log2Ceil(maxNodes + 1).W))
  val activeReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val sReadStack :: sReadNode :: sWriteNode :: Nil = Enum(3)
  val traversalPhaseReg = RegInit(sReadStack)
  val popIndexReg = Reg(UInt(stackIndexBits.W))
  val sourceIndexReg = Reg(UInt(nodeIndexBits.W))
  val sourceNodeReg =
    Reg(new HuffmanTreeNode(symbolBits, maxCodeEntries))
  val destinationReg = Reg(UInt(log2Ceil(maxNodes + 1).W))
  val hasParentReg = Reg(Bool())
  val parentDestinationReg = Reg(UInt(8.W))
  val rightBranchReg = Reg(Bool())

  val incomingLeafCount =
    (Cat(0.U(1.W), io.in.bits.nodeCount) + 1.U) >> 1
  val lanesValid = (0 until maxNodes).map { index =>
    val active = index.U < io.in.bits.nodeCount
    val leaf = index.U < incomingLeafCount
    val node = io.in.bits.nodes(index)
    val activeValid = Mux(
      leaf,
      node.terminal && node.symbol >= io.in.bits.symbolOffset &&
        !node.leftValid && !node.rightValid,
      !node.terminal && node.symbol === 0.U &&
        node.leftValid && node.rightValid &&
        node.leftIndex < index.U && node.rightIndex < index.U
    )
    val inactiveCanonical =
      !node.terminal && node.symbol === 0.U &&
        !node.leftValid && node.leftIndex === 0.U &&
        !node.rightValid && node.rightIndex === 0.U
    Mux(active, activeValid, inactiveCanonical)
  }.reduce(_ && _)
  val incomingValid = if (validateInput) {
    io.in.bits.nodeCount =/= 0.U &&
        io.in.bits.nodeCount <= maxNodes.U &&
        io.in.bits.nodeCount(0) &&
        incomingLeafCount =/= 0.U &&
        incomingLeafCount <= maxCodeEntries.U &&
        io.in.bits.rootIndex === io.in.bits.nodeCount - 1.U &&
        io.in.bits.symbolCount =/= 0.U &&
        io.in.bits.symbolCount <= maxFrameSymbols.U &&
        io.in.bits.stateNum >= 2.U &&
        lanesValid
  } else {
    true.B
  }

  io.in.ready := !activeReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := io.in.fire && !incomingValid
  io.error.bits := StreamStatus.MalformedStream

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire && incomingValid) {
    treeReg := io.in.bits
    outReg.frameId := io.in.bits.frameId
    outReg.symbolCount := io.in.bits.symbolCount
    outReg.symbolOffset := io.in.bits.symbolOffset
    outReg.nodeCount := io.in.bits.nodeCount
    outReg.halfStateNum := io.in.bits.stateNum >> 1
    for (index <- 0 until maxNodes) {
      outReg.left(index) := 0.U
      outReg.right(index) := 0.U
      outReg.values(index) := 0.U
      outReg.terminal(index) := false.B
    }
    stack(0) := io.in.bits.rootIndex
    parentStack(0) := 0.U
    rightBranchStack(0) := false.B
    hasParentStack(0) := false.B
    stackDepthReg := 1.U
    visitCountReg := 0.U
    activeReg := true.B
    traversalPhaseReg := sReadStack
  }

  when(activeReg) {
    switch(traversalPhaseReg) {
      is(sReadStack) {
        val popIndex = stackDepthReg - 1.U
        popIndexReg := popIndex
        sourceIndexReg := stack(popIndex)
        destinationReg := visitCountReg
        hasParentReg := hasParentStack(popIndex)
        parentDestinationReg := parentStack(popIndex)
        rightBranchReg := rightBranchStack(popIndex)
        traversalPhaseReg := sReadNode
      }

      is(sReadNode) {
        sourceNodeReg := treeReg.nodes(sourceIndexReg)
        traversalPhaseReg := sWriteNode
      }

      is(sWriteNode) {
        val destinationByte = destinationReg.pad(8)
        when(hasParentReg) {
          when(rightBranchReg) {
            outReg.right(parentDestinationReg) := destinationByte
          }.otherwise {
            outReg.left(parentDestinationReg) := destinationByte
          }
        }

        outReg.terminal(destinationReg) := sourceNodeReg.terminal
        when(sourceNodeReg.terminal) {
          outReg.values(destinationReg) :=
            sourceNodeReg.symbol - treeReg.symbolOffset
          stackDepthReg := popIndexReg
        }.otherwise {
          // Replace the popped entry with right, then push left on top.
          stack(popIndexReg) := sourceNodeReg.rightIndex
          parentStack(popIndexReg) := destinationByte
          rightBranchStack(popIndexReg) := true.B
          hasParentStack(popIndexReg) := true.B
          stack(popIndexReg + 1.U) := sourceNodeReg.leftIndex
          parentStack(popIndexReg + 1.U) := destinationByte
          rightBranchStack(popIndexReg + 1.U) := false.B
          hasParentStack(popIndexReg + 1.U) := true.B
          stackDepthReg := stackDepthReg + 1.U
        }

        visitCountReg := visitCountReg + 1.U
        traversalPhaseReg := sReadStack
        when(destinationReg + 1.U === treeReg.nodeCount) {
          activeReg := false.B
          outValidReg := true.B
        }
      }
    }
  }
}

/**
  * Serializes the exact SZ3 Huffman-tree byte record used by the local C++.
  *
  * Layout: signed offset LE32, node count BE32, half-state count BE32, endian
  * marker zero, then complete `L`, `R`, `C` (LE32), and terminal arrays.
  * The bounded contract deliberately supports at most 255 nodes, selecting
  * SZ3's one-byte child-index representation.
  */
class Sz3HuffmanTreeSerializer(
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16,
    val validateTreeRecord: Boolean = true
) extends Module {
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val maxBytes = 13 + 7 * maxNodes

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Sz3HuffmanTreeMetadata(
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val recordReg = Reg(new Sz3HuffmanTreeMetadata(
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  ))
  val byteIndexReg = RegInit(0.U(log2Ceil(maxBytes).W))
  val activeReg = RegInit(false.B)

  val incomingValid = if (validateTreeRecord) {
    val lanesValid = (0 until maxNodes).map { index =>
      val active = index.U < io.in.bits.nodeCount
      val leaf = io.in.bits.terminal(index)
      val parentCount = PopCount((0 until maxNodes).map { parent =>
        parent.U < io.in.bits.nodeCount &&
          !io.in.bits.terminal(parent) &&
          (io.in.bits.left(parent) === index.U ||
            io.in.bits.right(parent) === index.U)
      })
      val parentValid = Mux(index.U === 0.U,
        parentCount === 0.U, parentCount === 1.U)
      val activeValid = Mux(
        leaf,
        io.in.bits.left(index) === 0.U &&
          io.in.bits.right(index) === 0.U && parentValid,
        io.in.bits.values(index) === 0.U &&
          io.in.bits.left(index) < io.in.bits.nodeCount &&
          io.in.bits.right(index) < io.in.bits.nodeCount &&
          io.in.bits.left(index) > index.U &&
          io.in.bits.right(index) > index.U && parentValid
      )
      val inactiveCanonical =
        io.in.bits.left(index) === 0.U &&
          io.in.bits.right(index) === 0.U &&
          io.in.bits.values(index) === 0.U &&
          !io.in.bits.terminal(index)
      Mux(active, activeValid, inactiveCanonical)
    }.reduce(_ && _)
    io.in.bits.symbolCount =/= 0.U &&
      io.in.bits.nodeCount =/= 0.U &&
      io.in.bits.nodeCount <= maxNodes.U &&
      io.in.bits.nodeCount(0) &&
      io.in.bits.halfStateNum =/= 0.U &&
      lanesValid
  } else {
    // Trusted mode is only for a tree already validated by an internal
    // deterministic producer; all standalone and external uses keep checking.
    true.B
  }

  io.in.ready := !activeReg
  io.error.valid := io.in.fire && !incomingValid
  io.error.bits := StreamStatus.MalformedStream

  val nodeCount = recordReg.nodeCount
  val positionBits = log2Ceil(maxBytes + 1)
  val nodeCountWide = nodeCount.pad(positionBits)
  val leftStart = 13.U(positionBits.W)
  val rightStart = leftStart + nodeCountWide
  val valueStart = rightStart + nodeCountWide
  val terminalStart = valueStart + (nodeCountWide << 2)
  val finalIndex = terminalStart + nodeCountWide - 1.U
  val currentByte = WireDefault(0.U(8.W))

  when(byteIndexReg < 4.U) {
    currentByte :=
      (recordReg.symbolOffset >> (byteIndexReg << 3))(7, 0)
  }.elsewhen(byteIndexReg < 8.U) {
    currentByte :=
      (recordReg.nodeCount.pad(32) >> ((7.U - byteIndexReg) << 3))(7, 0)
  }.elsewhen(byteIndexReg < 12.U) {
    currentByte :=
      (recordReg.halfStateNum >> ((11.U - byteIndexReg) << 3))(7, 0)
  }.elsewhen(byteIndexReg === 12.U) {
    currentByte := 0.U
  }.elsewhen(byteIndexReg < rightStart) {
    currentByte := recordReg.left(byteIndexReg - leftStart)
  }.elsewhen(byteIndexReg < valueStart) {
    currentByte := recordReg.right(byteIndexReg - rightStart)
  }.elsewhen(byteIndexReg < terminalStart) {
    val relative = byteIndexReg - valueStart
    val valueIndex = relative >> 2
    val byteInValue = relative(1, 0)
    currentByte :=
      (recordReg.values(valueIndex) >> (byteInValue << 3))(7, 0)
  }.otherwise {
    currentByte := recordReg.terminal(byteIndexReg - terminalStart)
  }

  io.out.valid := activeReg
  io.out.bits.data := currentByte
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := byteIndexReg === 0.U
  io.out.bits.frameEnd := byteIndexReg === finalIndex

  when(io.in.fire && incomingValid) {
    recordReg := io.in.bits
    byteIndexReg := 0.U
    activeReg := true.B
  }

  when(io.out.fire) {
    when(byteIndexReg === finalIndex) {
      activeReg := false.B
      byteIndexReg := 0.U
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/**
  * Parses and validates the bounded one-byte-index SZ3 Huffman-tree record.
  *
  * `frameId` and decoded symbol count arrive separately because SZ3 does not
  * include them in this sub-record. Malformed markers, sizes, child indices,
  * inactive padding, and preorder direction are rejected before output.
  */
class Sz3HuffmanTreeParser(
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16,
    val useIncrementalValidation: Boolean = false,
    val symbolBits: Int = Sz3IntConstants.QuantIndexBits
) extends Module {
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  require(symbolBits >= 1 && symbolBits <= 31)
  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val maxBytes = 13 + 7 * maxNodes

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3HuffmanTreeParseConfig(
      maxFrameSymbols,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new Sz3HuffmanTreeMetadata(
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val configuredReg = RegInit(false.B)
  val frameIdReg = Reg(UInt(frameIdBits.W))
  val symbolCountReg = Reg(UInt(log2Ceil(maxFrameSymbols + 1).W))
  val byteIndexReg = RegInit(0.U(log2Ceil(maxBytes).W))
  val symbolOffsetReg = RegInit(0.U(32.W))
  val nodeCountReg = RegInit(0.U(log2Ceil(maxNodes + 1).W))
  val halfStateNumReg = RegInit(0.U(32.W))
  val leftReg = RegInit(VecInit(Seq.fill(maxNodes)(0.U(8.W))))
  val rightReg = RegInit(VecInit(Seq.fill(maxNodes)(0.U(8.W))))
  val valueReg = RegInit(VecInit(Seq.fill(maxNodes)(0.U(32.W))))
  val terminalReg = RegInit(VecInit(Seq.fill(maxNodes)(false.B)))
  val outReg = Reg(new Sz3HuffmanTreeMetadata(
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  ))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val completedNodeCount =
    (nodeCountReg << 8) | byte
  val activeNodeCount = Mux(byteIndexReg === 7.U,
    completedNodeCount, nodeCountReg)
  val leftStart = 13.U
  val rightStart = leftStart + activeNodeCount
  val valueStart = rightStart + activeNodeCount
  val terminalStart = valueStart + (activeNodeCount << 2)
  val finalIndex = terminalStart + activeNodeCount - 1.U
  val headerNodeCountInvalid =
    byteIndexReg === 7.U &&
      (completedNodeCount === 0.U ||
        completedNodeCount > maxNodes.U ||
        !completedNodeCount(0))
  val finalKnown = byteIndexReg >= 8.U && nodeCountReg =/= 0.U
  val terminalNodeIndex = byteIndexReg - terminalStart
  val inTerminalRecord =
    finalKnown && byteIndexReg >= terminalStart &&
      byteIndexReg <= finalIndex

  /*
   * The baseline validates every node against every possible parent in the
   * final-byte cycle. This optional path validates the current node as each
   * terminal byte arrives. All left/right/value arrays are already complete at
   * that point, and preorder requires every legal parent to precede its child.
   * The work therefore falls from an all-node O(nodes^2) final cone to one
   * O(nodes) check per terminal byte.
   */
  val incrementalTerminalInvalid =
    if (useIncrementalValidation) {
      val currentLeaf = byte(0)
      val currentLeft = leftReg(terminalNodeIndex)
      val currentRight = rightReg(terminalNodeIndex)
      val currentValue = valueReg(terminalNodeIndex)
      val terminalAt = VecInit((0 until maxNodes).map { index =>
        Mux(
          index.U === terminalNodeIndex,
          currentLeaf,
          terminalReg(index)
        )
      })
      val parentCount = PopCount((0 until maxNodes).map { parent =>
        parent.U < terminalNodeIndex && !terminalAt(parent) &&
          (leftReg(parent) === terminalNodeIndex ||
            rightReg(parent) === terminalNodeIndex)
      })
      val parentValid = Mux(
        terminalNodeIndex === 0.U,
        parentCount === 0.U,
        parentCount === 1.U
      )
      val stateNumWide = Cat(halfStateNumReg, 0.U(1.W))
      val restoredSymbol =
        Cat(0.U(1.W), symbolOffsetReg) +
          Cat(0.U(1.W), currentValue)
      val duplicateLeaf = currentLeaf &&
        VecInit((0 until maxNodes).map { index =>
          index.U < terminalNodeIndex &&
            terminalReg(index) &&
            valueReg(index) === currentValue
        }).asUInt.orR
      val leafValid =
        currentLeft === 0.U &&
          currentRight === 0.U &&
          currentValue < stateNumWide &&
          restoredSymbol <
            (BigInt(1) << symbolBits).U(33.W) &&
          !duplicateLeaf
      val internalValid =
        currentValue === 0.U &&
          currentLeft < nodeCountReg &&
          currentRight < nodeCountReg &&
          currentLeft > terminalNodeIndex &&
          currentRight > terminalNodeIndex
      inTerminalRecord &&
        !(Mux(currentLeaf, leafValid, internalValid) &&
          parentValid)
    } else {
      false.B
    }

  val finalTopologyInvalid =
    if (useIncrementalValidation) {
      false.B
    } else {
      val terminalAt = VecInit((0 until maxNodes).map { index =>
        Mux(
          index.U === nodeCountReg - 1.U,
          byte(0),
          terminalReg(index)
        )
      })
      val parsedLanesValid = (0 until maxNodes).map { index =>
        val active = index.U < nodeCountReg
        val leaf = terminalAt(index)
        val parentCount = PopCount((0 until maxNodes).map { parent =>
          parent.U < nodeCountReg && !terminalAt(parent) &&
            (leftReg(parent) === index.U ||
              rightReg(parent) === index.U)
        })
        val parentValid = Mux(
          index.U === 0.U,
          parentCount === 0.U,
          parentCount === 1.U
        )
        val activeValid = Mux(
          leaf,
          leftReg(index) === 0.U && rightReg(index) === 0.U,
          valueReg(index) === 0.U &&
            leftReg(index) < nodeCountReg &&
            rightReg(index) < nodeCountReg &&
            leftReg(index) > index.U &&
            rightReg(index) > index.U
        ) && parentValid
        val inactiveCanonical =
          leftReg(index) === 0.U && rightReg(index) === 0.U &&
            valueReg(index) === 0.U && !terminalAt(index)
        Mux(active, activeValid, inactiveCanonical)
      }.reduce(_ && _)
      val finalTopologyInvalid =
        finalKnown && byteIndexReg === finalIndex &&
          !parsedLanesValid
      finalTopologyInvalid
    }
  val markerInvalid =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (byteIndexReg === 0.U) ||
      io.in.bits.frameEnd =/= (finalKnown && byteIndexReg === finalIndex)
  val fixedFieldInvalid =
    (byteIndexReg === 7.U && headerNodeCountInvalid) ||
      (byteIndexReg === 11.U &&
        (((halfStateNumReg << 8) | byte) === 0.U)) ||
      (byteIndexReg >= 4.U && byteIndexReg <= 6.U && byte =/= 0.U) ||
      (byteIndexReg === 12.U && byte =/= 0.U) ||
      (finalKnown && byteIndexReg >= terminalStart && byte > 1.U)
  val malformed =
    markerInvalid || fixedFieldInvalid ||
      incrementalTerminalInvalid || finalTopologyInvalid

  io.cfg.ready := !configuredReg && !outValidReg
  io.in.ready := configuredReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(io.cfg.bits.symbolCount === 0.U ||
        io.cfg.bits.symbolCount > maxFrameSymbols.U) {
      errorValidReg := true.B
    }.otherwise {
      configuredReg := true.B
      frameIdReg := io.cfg.bits.frameId
      symbolCountReg := io.cfg.bits.symbolCount
      byteIndexReg := 0.U
      symbolOffsetReg := 0.U
      nodeCountReg := 0.U
      halfStateNumReg := 0.U
      for (index <- 0 until maxNodes) {
        leftReg(index) := 0.U
        rightReg(index) := 0.U
        valueReg(index) := 0.U
        terminalReg(index) := false.B
      }
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
    configuredReg := false.B
  }

  when(io.in.fire) {
    when(malformed) {
      configuredReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
      byteIndexReg := 0.U
    }.otherwise {
      when(byteIndexReg < 4.U) {
        symbolOffsetReg :=
          symbolOffsetReg | (byte << (byteIndexReg << 3))
      }.elsewhen(byteIndexReg < 8.U) {
        nodeCountReg := completedNodeCount
      }.elsewhen(byteIndexReg < 12.U) {
        halfStateNumReg := (halfStateNumReg << 8) | byte
      }.elsewhen(byteIndexReg >= leftStart &&
          byteIndexReg < rightStart) {
        leftReg(byteIndexReg - leftStart) := byte
      }.elsewhen(byteIndexReg >= rightStart &&
          byteIndexReg < valueStart) {
        rightReg(byteIndexReg - rightStart) := byte
      }.elsewhen(byteIndexReg >= valueStart &&
          byteIndexReg < terminalStart) {
        val relative = byteIndexReg - valueStart
        val valueIndex = relative >> 2
        val byteInValue = relative(1, 0)
        valueReg(valueIndex) :=
          valueReg(valueIndex) | (byte << (byteInValue << 3))
      }.elsewhen(byteIndexReg >= terminalStart) {
        terminalReg(byteIndexReg - terminalStart) := byte(0)
      }

      when(finalKnown && byteIndexReg === finalIndex) {
        outReg.frameId := frameIdReg
        outReg.symbolCount := symbolCountReg
        outReg.symbolOffset := symbolOffsetReg
        outReg.nodeCount := nodeCountReg
        outReg.halfStateNum := halfStateNumReg
        for (index <- 0 until maxNodes) {
          outReg.left(index) := leftReg(index)
          outReg.right(index) := rightReg(index)
          outReg.values(index) := valueReg(index)
          outReg.terminal(index) :=
            Mux(index.U === byteIndexReg - terminalStart,
              byte(0), terminalReg(index))
        }
        configuredReg := false.B
        outValidReg := true.B
        byteIndexReg := 0.U
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
      }
    }
  }
}

object EmitSz3HuffmanTreeFormat extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3HuffmanTreeSerializer(64, 16),
    Array("--target-dir", "build/sz3_huffman_tree_serializer")
  )
}
