/*
 * ReMoZ | coding | BoundedSparseHuffmanTreeBuilder
 *
 * - Input: in (SparseSymbolHistogramRecord).
 * - Outputs: out (HuffmanTreeRecord), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Builds a deterministic Huffman tree from an explicit sparse histogram.
  *
  * The input contract already sorts active entries by absolute symbol. Leaves
  * are therefore created in that order, and merges select the lowest
  * `(frequency, creation index)` pair. This is the same tie policy as the
  * contiguous builder, while preserving widely separated symbols verbatim in
  * the reusable tree and any format-specific serialization derived from it.
  */
class BoundedSparseHuffmanTreeBuilder(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSymbols)
  require(maxCodeEntries <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val entryIndexBits = math.max(1, log2Ceil(maxCodeEntries))
  private val entryCountBits = log2Ceil(maxCodeEntries + 1)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))
  private val nodeCountBits = log2Ceil(maxNodes + 1)
  private val frequencySumBits =
    symbolCountBits + log2Ceil(maxCodeEntries + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SparseSymbolHistogramRecord(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )))
    val out = Decoupled(new HuffmanTreeRecord(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sLoadLeaves :: sMerge :: Nil = Enum(3)
  val stateReg = RegInit(sIdle)
  val outValidReg = RegInit(false.B)
  val histogramReg = Reg(new SparseSymbolHistogramRecord(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  ))
  val outReg = Reg(new HuffmanTreeRecord(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  ))

  val nodeFrequencyReg =
    Reg(Vec(maxNodes, UInt(symbolCountBits.W)))
  val nodeLiveReg =
    RegInit(VecInit(Seq.fill(maxNodes)(false.B)))
  val scanIndexReg = RegInit(0.U(entryIndexBits.W))
  val nextNodeReg = RegInit(0.U(nodeCountBits.W))
  val activeNodeCountReg = RegInit(0.U(entryCountBits.W))

  val lanesCanonical = (0 until maxCodeEntries).map { index =>
    val active = index.U < io.in.bits.entryCount
    val entry = io.in.bits.entries(index)
    val ordered =
      if (index == 0) true.B
      else io.in.bits.entries(index - 1).symbol < entry.symbol
    Mux(
      active,
      entry.frequency =/= 0.U && ordered,
      entry.symbol === 0.U && entry.frequency === 0.U
    )
  }.reduce(_ && _)
  val frequencySum = io.in.bits.entries.foldLeft(
    0.U(frequencySumBits.W)
  ) { (sum, entry) =>
    sum + entry.frequency
  }
  val incomingInvalid =
    io.in.bits.symbolCount === 0.U ||
      io.in.bits.symbolCount > maxFrameSymbols.U ||
      io.in.bits.entryCount === 0.U ||
      io.in.bits.entryCount > maxCodeEntries.U ||
      !lanesCanonical ||
      frequencySum =/= io.in.bits.symbolCount

  io.in.ready := stateReg === sIdle && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := io.in.fire && incomingInvalid
  io.error.bits := StreamStatus.MalformedStream

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    when(incomingInvalid) {
      stateReg := sIdle
    }.otherwise {
      histogramReg := io.in.bits
      outReg.frameId := io.in.bits.frameId
      outReg.symbolCount := io.in.bits.symbolCount
      outReg.symbolOffset := io.in.bits.entries(0).symbol
      outReg.stateNum :=
        Cat(0.U(1.W),
          io.in.bits.entries(io.in.bits.entryCount - 1.U).symbol) -
          Cat(0.U(1.W), io.in.bits.entries(0).symbol) + 2.U
      outReg.nodeCount := 0.U
      outReg.rootIndex := 0.U
      for (index <- 0 until maxNodes) {
        nodeFrequencyReg(index) := 0.U
        nodeLiveReg(index) := false.B
        outReg.nodes(index).terminal := false.B
        outReg.nodes(index).symbol := 0.U
        outReg.nodes(index).leftValid := false.B
        outReg.nodes(index).leftIndex := 0.U
        outReg.nodes(index).rightValid := false.B
        outReg.nodes(index).rightIndex := 0.U
      }
      scanIndexReg := 0.U
      nextNodeReg := 0.U
      activeNodeCountReg := 0.U
      stateReg := sLoadLeaves
    }
  }

  when(stateReg === sLoadLeaves) {
    val entry = histogramReg.entries(scanIndexReg)
    nodeFrequencyReg(scanIndexReg) := entry.frequency
    nodeLiveReg(scanIndexReg) := true.B
    outReg.nodes(scanIndexReg).terminal := true.B
    outReg.nodes(scanIndexReg).symbol := entry.symbol

    when(scanIndexReg === histogramReg.entryCount - 1.U) {
      nextNodeReg := histogramReg.entryCount
      activeNodeCountReg := histogramReg.entryCount
      when(histogramReg.entryCount === 1.U) {
        outReg.nodeCount := 1.U
        outReg.rootIndex := 0.U
        outValidReg := true.B
        stateReg := sIdle
      }.otherwise {
        stateReg := sMerge
      }
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
    }
  }

  // Stable two-minimum selection over the active creation-order node set.
  var firstValid: Bool = false.B
  var firstFrequency: UInt = 0.U(symbolCountBits.W)
  var firstIndex: UInt = 0.U(nodeIndexBits.W)
  var secondValid: Bool = false.B
  var secondFrequency: UInt = 0.U(symbolCountBits.W)
  var secondIndex: UInt = 0.U(nodeIndexBits.W)
  for (index <- 0 until maxNodes) {
    val candidateValid = nodeLiveReg(index)
    val candidateFrequency = nodeFrequencyReg(index)
    val candidateIndex = index.U(nodeIndexBits.W)
    val beforeFirst =
      candidateValid &&
        (!firstValid ||
          candidateFrequency < firstFrequency ||
          (candidateFrequency === firstFrequency &&
            candidateIndex < firstIndex))
    val beforeSecond =
      candidateValid && !beforeFirst &&
        (!secondValid ||
          candidateFrequency < secondFrequency ||
          (candidateFrequency === secondFrequency &&
            candidateIndex < secondIndex))

    val nextSecondValid =
      Mux(beforeFirst, firstValid, Mux(beforeSecond, true.B, secondValid))
    val nextSecondFrequency = Mux(
      beforeFirst,
      firstFrequency,
      Mux(beforeSecond, candidateFrequency, secondFrequency)
    )
    val nextSecondIndex = Mux(
      beforeFirst,
      firstIndex,
      Mux(beforeSecond, candidateIndex, secondIndex)
    )
    firstValid = firstValid || beforeFirst
    firstFrequency = Mux(beforeFirst, candidateFrequency, firstFrequency)
    firstIndex = Mux(beforeFirst, candidateIndex, firstIndex)
    secondValid = nextSecondValid
    secondFrequency = nextSecondFrequency
    secondIndex = nextSecondIndex
  }

  when(stateReg === sMerge) {
    assert(firstValid && secondValid)
    val parentIndex = nextNodeReg(nodeIndexBits - 1, 0)

    nodeLiveReg(firstIndex) := false.B
    nodeLiveReg(secondIndex) := false.B
    nodeFrequencyReg(parentIndex) := firstFrequency + secondFrequency
    nodeLiveReg(parentIndex) := true.B
    outReg.nodes(parentIndex).terminal := false.B
    outReg.nodes(parentIndex).symbol := 0.U
    outReg.nodes(parentIndex).leftValid := true.B
    outReg.nodes(parentIndex).leftIndex := firstIndex
    outReg.nodes(parentIndex).rightValid := true.B
    outReg.nodes(parentIndex).rightIndex := secondIndex
    nextNodeReg := nextNodeReg + 1.U
    activeNodeCountReg := activeNodeCountReg - 1.U

    when(activeNodeCountReg === 2.U) {
      outReg.nodeCount := nextNodeReg + 1.U
      outReg.rootIndex := parentIndex
      outValidReg := true.B
      stateReg := sIdle
    }
  }
}

/**
  * Atomically forks one sparse-built topology to the public tree output and
  * the reusable tree-to-codebook converter.
  */
class BoundedSparseHuffmanBuildArtifactBuilder(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SparseSymbolHistogramRecord(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )))
    val codebook = Decoupled(new HuffmanCodebook(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    ))
    val tree = Decoupled(new HuffmanTreeRecord(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val treeBuilder = Module(new BoundedSparseHuffmanTreeBuilder(
    symbolBits,
    maxFrameSymbols,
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
  io.tree.valid := treeBuilder.io.out.valid && converter.io.in.ready
  io.tree.bits := treeBuilder.io.out.bits
  converter.io.in.valid := treeBuilder.io.out.valid && io.tree.ready
  converter.io.in.bits := treeBuilder.io.out.bits
  treeBuilder.io.out.ready := io.tree.ready && converter.io.in.ready

  io.codebook <> converter.io.out
  io.error.valid :=
    treeBuilder.io.error.valid || converter.io.error.valid
  io.error.bits := Mux(
    treeBuilder.io.error.valid,
    treeBuilder.io.error.bits,
    converter.io.error.bits
  )
}

object EmitBoundedSparseHuffmanTreeBuilder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedSparseHuffmanTreeBuilder(16, 64, 16),
    Array("--target-dir", "build/bounded_sparse_huffman_tree_builder")
  )
}
