/*
 * ReMoZ | coding | BoundedHuffmanCodebookBuilder
 *
 * - Input: in (SymbolHistogramRecord).
 * - Outputs: out (HuffmanCodebook), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Converts a canonical creation-order Huffman tree into an explicit codebook.
  *
  * Leaves occupy the first `(nodeCount + 1) / 2` lanes. Parent relationships
  * are found from the bounded child arrays while each leaf walks to the root.
  * Branch bits are accumulated leaf-to-root into a right-aligned code.
  */
class HuffmanTreeToCodebook(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(maxCodeBits >= math.max(1, maxCodeEntries - 1))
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

  val sIdle :: sStartLeaf :: sWalkLeaf :: Nil = Enum(3)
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
  val leafCountReg = Reg(UInt(entryCountBits.W))
  val leafIndexReg = RegInit(0.U(entryIndexBits.W))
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
  val incomingValid = nodeCountValid && headerValid && lanesValid

  io.in.ready := stateReg === sIdle && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := io.in.fire && !incomingValid
  io.error.bits := StreamStatus.MalformedStream

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    when(incomingValid) {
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
      leafIndexReg := 0.U
      stateReg := sStartLeaf
    }
  }

  val parentMatches = VecInit((0 until maxNodes).map { index =>
    val node = treeReg.nodes(index)
    index.U < treeReg.nodeCount && !node.terminal &&
      ((node.leftValid && node.leftIndex === walkNodeReg) ||
        (node.rightValid && node.rightIndex === walkNodeReg))
  })
  val parentFound = parentMatches.asUInt.orR
  val parentIndex = PriorityEncoder(parentMatches)
  val parentNode = treeReg.nodes(parentIndex)
  val branchIsRight =
    parentNode.rightValid && parentNode.rightIndex === walkNodeReg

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

object EmitHuffmanTreeToCodebook extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanTreeToCodebook(16, 64, 16, 16),
    Array("--target-dir", "build/huffman_tree_to_codebook")
  )
}

/**
  * Compatibility wrapper retaining the original histogram-to-codebook API.
  *
  * Tree construction is now the single source of ordering/topology truth;
  * the explicit codebook is derived from that reusable record.
  */
class BoundedHuffmanCodebookBuilder(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxAlphabetSize: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SymbolHistogramRecord(
      symbolBits,
      maxFrameSymbols,
      maxAlphabetSize,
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

  val treeBuilder = Module(new BoundedHuffmanTreeBuilder(
    symbolBits,
    maxFrameSymbols,
    maxAlphabetSize,
    maxCodeEntries,
    frameIdBits
  ))
  val converter = Module(new HuffmanTreeToCodebook(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    frameIdBits
  ))

  treeBuilder.io.in <> io.in
  converter.io.in <> treeBuilder.io.out
  io.out <> converter.io.out
  io.error.valid := treeBuilder.io.error.valid || converter.io.error.valid
  io.error.bits := Mux(
    treeBuilder.io.error.valid,
    treeBuilder.io.error.bits,
    converter.io.error.bits
  )
}

object EmitBoundedHuffmanCodebookBuilder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedHuffmanCodebookBuilder(16, 64, 16, 16, 16),
    Array("--target-dir", "build/bounded_huffman_codebook_builder")
  )
}
