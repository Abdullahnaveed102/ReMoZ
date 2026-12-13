/*
 * ReMoZ | sz3 | Sz3HuffmanCodebookRecovery
 *
 * - Input: in (Sz3HuffmanTreeMetadata).
 * - Outputs: out (HuffmanCodebook), error (StreamStatus).
 */

package modularhwcomp.formats.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Reconstructs an executable prefix codebook from SZ3 preorder tree arrays.
  *
  * Each preorder leaf walks toward root index zero by finding its unique
  * parent. Right branches set the corresponding low code bit while the walk
  * proceeds leaf-to-root, yielding the same right-aligned codes consumed by
  * the reusable Huffman encoder and decoders. Relative leaf values are checked
  * against the serialized state range before the unsigned SZ3 symbol offset is
  * restored.
  */
class Sz3HuffmanTreeToCodebook(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16,
    val trustValidatedInput: Boolean = false
) extends Module {
  require(symbolBits >= 1 && symbolBits <= 31)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  require(maxCodeBits >= math.max(1, maxCodeEntries - 1))
  require(frameIdBits >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))
  private val entryCountBits = log2Ceil(maxCodeEntries + 1)
  private val entryIndexBits = math.max(1, log2Ceil(maxCodeEntries))
  private val codeLengthBits = log2Ceil(maxCodeBits + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Sz3HuffmanTreeMetadata(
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

  val sIdle :: sScan :: sWalk :: Nil = Enum(3)
  val stateReg = RegInit(sIdle)
  val treeReg = Reg(new Sz3HuffmanTreeMetadata(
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
  val leafCountReg = Reg(UInt(entryCountBits.W))
  val scanNodeReg = RegInit(0.U(nodeIndexBits.W))
  val entryIndexReg = RegInit(0.U(entryIndexBits.W))
  val walkNodeReg = Reg(UInt(nodeIndexBits.W))
  val walkCodeReg = RegInit(0.U(maxCodeBits.W))
  val walkLengthReg = RegInit(0.U(codeLengthBits.W))

  val incomingLeafCount =
    (Cat(0.U(1.W), io.in.bits.nodeCount) + 1.U) >> 1
  val stateNumWide = Cat(io.in.bits.halfStateNum, 0.U(1.W))
  // The exact staged reader may select this fast path only after its parser has
  // incrementally checked topology, leaf ranges, and leaf uniqueness. Other
  // callers retain the complete standalone validation by default.
  val structuralValidation = if (trustValidatedInput) {
    true.B
  } else {
    val lanesValid = (0 until maxNodes).map { index =>
      val active = index.U < io.in.bits.nodeCount
      val leaf = io.in.bits.terminal(index)
      val parentCount = PopCount((0 until maxNodes).map { parent =>
        parent.U < io.in.bits.nodeCount &&
          !io.in.bits.terminal(parent) &&
          (io.in.bits.left(parent) === index.U ||
            io.in.bits.right(parent) === index.U)
      })
      val parentValid = Mux(
        index.U === 0.U,
        parentCount === 0.U,
        parentCount === 1.U
      )
      val restoredSymbol =
        Cat(0.U(1.W), io.in.bits.symbolOffset) +
          Cat(0.U(1.W), io.in.bits.values(index))
      val leafValid =
        io.in.bits.left(index) === 0.U &&
          io.in.bits.right(index) === 0.U &&
          io.in.bits.values(index) < stateNumWide &&
          restoredSymbol < (BigInt(1) << symbolBits).U(33.W)
      val internalValid =
        io.in.bits.values(index) === 0.U &&
          io.in.bits.left(index) < io.in.bits.nodeCount &&
          io.in.bits.right(index) < io.in.bits.nodeCount &&
          io.in.bits.left(index) > index.U &&
          io.in.bits.right(index) > index.U
      val activeValid =
        Mux(leaf, leafValid, internalValid) && parentValid
      val inactiveCanonical =
        io.in.bits.left(index) === 0.U &&
          io.in.bits.right(index) === 0.U &&
          io.in.bits.values(index) === 0.U &&
          !io.in.bits.terminal(index)
      Mux(active, activeValid, inactiveCanonical)
    }.reduce(_ && _)
    val leafSymbolsUnique = (for {
      first <- 0 until maxNodes
      second <- first + 1 until maxNodes
    } yield {
      val bothLeaves =
        first.U < io.in.bits.nodeCount &&
          second.U < io.in.bits.nodeCount &&
          io.in.bits.terminal(first) &&
          io.in.bits.terminal(second)
      !bothLeaves ||
        io.in.bits.values(first) =/= io.in.bits.values(second)
    }).foldLeft(true.B)(_ && _)
    lanesValid && leafSymbolsUnique
  }
  val incomingValid =
    io.in.bits.symbolCount =/= 0.U &&
      io.in.bits.symbolCount <= maxFrameSymbols.U &&
      io.in.bits.nodeCount =/= 0.U &&
      io.in.bits.nodeCount <= maxNodes.U &&
      io.in.bits.nodeCount(0) &&
      incomingLeafCount =/= 0.U &&
      incomingLeafCount <= maxCodeEntries.U &&
      io.in.bits.halfStateNum =/= 0.U &&
      io.in.bits.symbolOffset < (BigInt(1) << symbolBits).U(32.W) &&
      structuralValidation

  io.in.ready := stateReg === sIdle && !outValidReg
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
    outReg.entryCount := incomingLeafCount
    for (index <- 0 until maxCodeEntries) {
      outReg.entries(index).symbol := 0.U
      outReg.entries(index).code := 0.U
      outReg.entries(index).bitLength := 0.U
    }
    leafCountReg := incomingLeafCount
    scanNodeReg := 0.U
    entryIndexReg := 0.U
    stateReg := sScan
  }

  when(stateReg === sScan) {
    when(treeReg.terminal(scanNodeReg)) {
      walkNodeReg := scanNodeReg
      walkCodeReg := 0.U
      walkLengthReg := 0.U
      stateReg := sWalk
    }.otherwise {
      scanNodeReg := scanNodeReg + 1.U
    }
  }

  val parentMatches = VecInit((0 until maxNodes).map { index =>
    index.U < treeReg.nodeCount &&
      !treeReg.terminal(index) &&
      (treeReg.left(index) === walkNodeReg ||
        treeReg.right(index) === walkNodeReg)
  })
  val parentFound = parentMatches.asUInt.orR
  val parentIndex = PriorityEncoder(parentMatches)
  val branchIsRight =
    treeReg.right(parentIndex) === walkNodeReg

  when(stateReg === sWalk) {
    when(walkNodeReg === 0.U) {
      val oneSymbol = leafCountReg === 1.U
      val restoredSymbol =
        treeReg.symbolOffset + treeReg.values(scanNodeReg)
      outReg.entries(entryIndexReg).symbol := restoredSymbol
      outReg.entries(entryIndexReg).code :=
        Mux(oneSymbol, 0.U, walkCodeReg)
      outReg.entries(entryIndexReg).bitLength :=
        Mux(oneSymbol, 1.U, walkLengthReg)
      when(entryIndexReg === leafCountReg - 1.U) {
        outValidReg := true.B
        stateReg := sIdle
      }.otherwise {
        entryIndexReg := entryIndexReg + 1.U
        scanNodeReg := scanNodeReg + 1.U
        stateReg := sScan
      }
    }.otherwise {
      assert(parentFound)
      when(branchIsRight) {
        walkCodeReg :=
          walkCodeReg | (1.U(maxCodeBits.W) << walkLengthReg)
      }
      walkLengthReg := walkLengthReg + 1.U
      walkNodeReg := parentIndex
    }
  }
}

object EmitSz3HuffmanTreeToCodebook extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3HuffmanTreeToCodebook(16, 64, 16, 16),
    Array("--target-dir", "build/sz3_huffman_tree_to_codebook")
  )
}
