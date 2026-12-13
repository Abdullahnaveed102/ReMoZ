/*
 * ReMoZ | coding | HuffmanTreeToCodebookParentTable
 *
 * - Input: in (HuffmanTreeRecord).
 * - Outputs: out (HuffmanCodebook), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Timing-oriented tree-to-codebook conversion with a registered parent table.
  *
  * The baseline converter performs an all-node associative parent search for
  * every step of every leaf walk. This candidate scans the internal nodes once
  * per frame, records each child's first creation-order parent and branch, and
  * then performs the same leaf-to-root walk through indexed table reads.
  * Canonical codebook fields, right-aligned code bits, output stalls, and clean
  * frame reuse are unchanged; table construction uses three short registered
  * phases per internal node.
  *
  * Input validation is enabled by default and preserves the baseline's
  * immediate malformed-record error. A composed module may disable only this
  * duplicate validation when its input is produced by a trusted tree builder
  * behind an already checked boundary.
  */
class HuffmanTreeToCodebookParentTable(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16,
    val validateInput: Boolean = true
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(maxCodeBits >= 1)
  require(frameIdBits >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))
  private val entryCountBits = log2Ceil(maxCodeEntries + 1)
  private val entryIndexBits = math.max(1, log2Ceil(maxCodeEntries))
  private val codeLengthBits = log2Ceil(maxCodeBits + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new HuffmanTreeRecord(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )))
    val out = Decoupled(new HuffmanCodebook(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sLoadParent :: sWriteLeft :: sWriteRight :: sStartLeaf :: sWalkLeaf :: Nil = Enum(6)
  val stateReg = RegInit(sIdle)
  val treeReg = Reg(new HuffmanTreeRecord(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  ))
  val outReg = Reg(new HuffmanCodebook(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    frameIdBits
  ))
  val outValidReg = RegInit(false.B)
  // A code-width bound may be smaller than the theoretical worst-case tree.
  val depthErrorReg = RegInit(false.B)

  val leafCountReg = Reg(UInt(entryCountBits.W))
  val leafIndexReg = RegInit(0.U(entryIndexBits.W))
  val parentNodeReg = RegInit(0.U(nodeIndexBits.W))
  val stagedParentNodeReg = Reg(UInt(nodeIndexBits.W))
  val parentLeftChildReg = Reg(UInt(nodeIndexBits.W))
  val parentRightChildReg = Reg(UInt(nodeIndexBits.W))
  val parentValidReg = RegInit(VecInit(Seq.fill(maxNodes)(false.B)))
  val parentIndexReg = Reg(Vec(maxNodes, UInt(nodeIndexBits.W)))
  val parentIsRightReg = RegInit(VecInit(Seq.fill(maxNodes)(false.B)))

  val walkNodeReg = Reg(UInt(nodeIndexBits.W))
  val walkCodeReg = RegInit(0.U(maxCodeBits.W))
  val walkLengthReg = RegInit(0.U(codeLengthBits.W))

  val incomingLeafCount =
    (Cat(0.U(1.W), io.in.bits.nodeCount) + 1.U) >> 1
  val nodeCountValid =
    io.in.bits.nodeCount =/= 0.U &&
      io.in.bits.nodeCount <= maxNodes.U &&
      io.in.bits.nodeCount(0) &&
      incomingLeafCount =/= 0.U &&
      incomingLeafCount <= maxCodeEntries.U
  val headerValid =
    io.in.bits.symbolCount =/= 0.U &&
      io.in.bits.symbolCount <= maxFrameSymbols.U &&
      io.in.bits.rootIndex < io.in.bits.nodeCount &&
      io.in.bits.stateNum >= 2.U
  val lanesValid = (0 until maxNodes).map { index =>
    val active = index.U < io.in.bits.nodeCount
    val leaf = index.U < incomingLeafCount
    val node = io.in.bits.nodes(index)
    val activeValid = Mux(
      leaf,
      node.terminal && !node.leftValid && !node.rightValid,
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
  val incomingInvalid = if (validateInput) {
    !(nodeCountValid && headerValid && lanesValid)
  } else {
    false.B
  }

  io.in.ready := stateReg === sIdle && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  depthErrorReg := false.B
  io.error.valid := (io.in.fire && incomingInvalid) || depthErrorReg
  io.error.bits := Mux(
    depthErrorReg, StreamStatus.CapacityExceeded,
    StreamStatus.MalformedStream)

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    when(incomingInvalid) {
      stateReg := sIdle
    }.otherwise {
      treeReg := io.in.bits
      outReg.frameId := io.in.bits.frameId
      outReg.symbolCount := io.in.bits.symbolCount
      outReg.entryCount := incomingLeafCount
      for (index <- 0 until maxCodeEntries) {
        outReg.entries(index).symbol := 0.U
        outReg.entries(index).code := 0.U
        outReg.entries(index).bitLength := 0.U
      }
      for (index <- 0 until maxNodes) {
        if (validateInput) {
          parentValidReg(index) := false.B
        }
        parentIndexReg(index) := 0.U
        parentIsRightReg(index) := false.B
      }
      leafCountReg := incomingLeafCount
      leafIndexReg := 0.U
      parentNodeReg := incomingLeafCount
      when(incomingLeafCount === 1.U) {
        stateReg := sStartLeaf
      }.otherwise {
        stateReg := sLoadParent
      }
    }
  }

  // Creation-order scanning and first-writer retention reproduce the baseline
  // PriorityEncoder choice even for a structurally odd multiple-parent record.
  when(stateReg === sLoadParent) {
    val parentNode = treeReg.nodes(parentNodeReg)
    parentLeftChildReg := parentNode.leftIndex
    parentRightChildReg := parentNode.rightIndex
    stagedParentNodeReg := parentNodeReg
    stateReg := sWriteLeft
  }

  when(stateReg === sWriteLeft) {
    if (validateInput) {
      // Standalone checked mode retains first-writer behavior for a
      // structurally valid but multiply-parented malformed tree.
      when(!parentValidReg(parentLeftChildReg)) {
        parentValidReg(parentLeftChildReg) := true.B
        parentIndexReg(parentLeftChildReg) := stagedParentNodeReg
        parentIsRightReg(parentLeftChildReg) := false.B
      }
    } else {
      // A deterministic tree builder assigns exactly one parent to every
      // non-root node. Its trusted composition can therefore write the table
      // directly, avoiding a wide dynamic read/modify/write enable cone.
      parentValidReg(parentLeftChildReg) := true.B
      parentIndexReg(parentLeftChildReg) := stagedParentNodeReg
      parentIsRightReg(parentLeftChildReg) := false.B
    }
    stateReg := sWriteRight
  }

  when(stateReg === sWriteRight) {
    if (validateInput) {
      when(!parentValidReg(parentRightChildReg)) {
        parentValidReg(parentRightChildReg) := true.B
        parentIndexReg(parentRightChildReg) := stagedParentNodeReg
        parentIsRightReg(parentRightChildReg) := true.B
      }
    } else {
      parentValidReg(parentRightChildReg) := true.B
      parentIndexReg(parentRightChildReg) := stagedParentNodeReg
      parentIsRightReg(parentRightChildReg) := true.B
    }

    when(stagedParentNodeReg === treeReg.rootIndex) {
      stateReg := sStartLeaf
    }.otherwise {
      parentNodeReg := stagedParentNodeReg + 1.U
      stateReg := sLoadParent
    }
  }

  when(stateReg === sStartLeaf) {
    walkNodeReg := leafIndexReg
    walkCodeReg := 0.U
    walkLengthReg := 0.U
    stateReg := sWalkLeaf
  }

  when(stateReg === sWalkLeaf) {
    when(walkNodeReg === treeReg.rootIndex) {
      val oneSymbol = leafCountReg === 1.U
      outReg.entries(leafIndexReg).symbol :=
        treeReg.nodes(leafIndexReg).symbol
      outReg.entries(leafIndexReg).code :=
        Mux(oneSymbol, 0.U, walkCodeReg)
      outReg.entries(leafIndexReg).bitLength :=
        Mux(oneSymbol, 1.U, walkLengthReg)
      when(leafIndexReg === leafCountReg - 1.U) {
        outValidReg := true.B
        stateReg := sIdle
      }.otherwise {
        leafIndexReg := leafIndexReg + 1.U
        stateReg := sStartLeaf
      }
    }.otherwise {
      // Reject over-depth trees instead of truncating an otherwise valid code.
      when(walkLengthReg === maxCodeBits.U) {
        depthErrorReg := true.B
        stateReg := sIdle
      }.otherwise {
        if (validateInput) {
          assert(parentValidReg(walkNodeReg))
        }
        when(parentIsRightReg(walkNodeReg)) {
          walkCodeReg :=
            walkCodeReg | (1.U(maxCodeBits.W) << walkLengthReg)
        }
        walkLengthReg := walkLengthReg + 1.U
        walkNodeReg := parentIndexReg(walkNodeReg)
      }
    }
  }
}

object EmitHuffmanTreeToCodebookParentTable extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanTreeToCodebookParentTable(16, 64, 16, 16),
    Array("--target-dir", "build/huffman_tree_to_codebook_parent_table")
  )
}
