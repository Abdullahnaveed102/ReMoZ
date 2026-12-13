/*
 * ReMoZ | coding | BoundedHuffmanTreeBuilder
 *
 * - Input: in (SymbolHistogramRecord).
 * - Outputs: out (HuffmanTreeRecord), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Builds the reusable tree topology paired with a bounded Huffman codebook.
  *
  * Leaves are created in ascending symbol order. Each merge selects the two
  * lowest `(frequency, creation index)` nodes, assigning the first to the
  * zero/left branch and the second to the one/right branch. This is the same
  * deterministic policy used by `BoundedHuffmanCodebookBuilder`.
  */
class BoundedHuffmanTreeBuilder(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxAlphabetSize: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxAlphabetSize >= 1)
  require(maxCodeEntries >= 1)
  require(maxAlphabetSize <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val alphabetIndexBits = math.max(1, log2Ceil(maxAlphabetSize))
  private val entryCountBits = log2Ceil(maxCodeEntries + 1)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))
  private val nodeCountBits = log2Ceil(maxNodes + 1)
  private val frequencySumBits =
    symbolCountBits + log2Ceil(maxAlphabetSize + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SymbolHistogramRecord(
      symbolBits,
      maxFrameSymbols,
      maxAlphabetSize,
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
  val histogramReg = Reg(new SymbolHistogramRecord(
    symbolBits,
    maxFrameSymbols,
    maxAlphabetSize,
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
  val nodeLiveReg = RegInit(VecInit(Seq.fill(maxNodes)(false.B)))
  val scanIndexReg = RegInit(0.U(alphabetIndexBits.W))
  val nextNodeReg = RegInit(0.U(nodeCountBits.W))
  val activeNodeCountReg = RegInit(0.U(entryCountBits.W))
  val minimumSymbolReg = Reg(UInt(symbolBits.W))
  val maximumSymbolReg = Reg(UInt(symbolBits.W))

  val alphabetEnd =
    Cat(0.U(1.W), io.in.bits.alphabetOffset) +
      io.in.bits.alphabetSize
  val configInvalid =
    io.in.bits.symbolCount === 0.U ||
      io.in.bits.symbolCount > maxFrameSymbols.U ||
      io.in.bits.alphabetSize === 0.U ||
      io.in.bits.alphabetSize > maxAlphabetSize.U ||
      alphabetEnd > (BigInt(1) << symbolBits).U((symbolBits + 1).W)
  val inactiveLanesCanonical = (0 until maxAlphabetSize).map { index =>
    index.U < io.in.bits.alphabetSize ||
      io.in.bits.frequencies(index) === 0.U
  }.reduce(_ && _)
  val frequencySum = io.in.bits.frequencies.foldLeft(
    0.U(frequencySumBits.W)
  ) { (sum, frequency) =>
    sum + frequency
  }
  val incomingEntryCount =
    PopCount(io.in.bits.frequencies.map(_ =/= 0.U))
  val recordInvalid =
    !inactiveLanesCanonical ||
      frequencySum =/= io.in.bits.symbolCount ||
      incomingEntryCount === 0.U ||
      incomingEntryCount > maxCodeEntries.U
  val incomingInvalid = configInvalid || recordInvalid

  io.in.ready := stateReg === sIdle && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := io.in.fire && incomingInvalid
  io.error.bits := Mux(
    configInvalid,
    StreamStatus.UnsupportedConfig,
    StreamStatus.MalformedStream
  )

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
      outReg.symbolOffset := 0.U
      outReg.stateNum := 0.U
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
      minimumSymbolReg := 0.U
      maximumSymbolReg := 0.U
      stateReg := sLoadLeaves
    }
  }

  when(stateReg === sLoadLeaves) {
    val frequency = histogramReg.frequencies(scanIndexReg)
    val hasLeaf = frequency =/= 0.U
    val nextNodeAfter = nextNodeReg + hasLeaf
    val activeAfter = activeNodeCountReg + hasLeaf
    val leafSymbol = histogramReg.alphabetOffset + scanIndexReg

    when(hasLeaf) {
      nodeFrequencyReg(nextNodeReg) := frequency
      nodeLiveReg(nextNodeReg) := true.B
      outReg.nodes(nextNodeReg).terminal := true.B
      outReg.nodes(nextNodeReg).symbol := leafSymbol
      when(activeNodeCountReg === 0.U) {
        minimumSymbolReg := leafSymbol
      }
      maximumSymbolReg := leafSymbol
    }

    when(scanIndexReg === histogramReg.alphabetSize - 1.U) {
      val completedMinimum =
        Mux(hasLeaf && activeNodeCountReg === 0.U,
          leafSymbol, minimumSymbolReg)
      val completedMaximum =
        Mux(hasLeaf, leafSymbol, maximumSymbolReg)
      outReg.symbolOffset := completedMinimum
      outReg.stateNum :=
        Cat(0.U(1.W), completedMaximum) -
          Cat(0.U(1.W), completedMinimum) + 2.U
      nextNodeReg := nextNodeAfter
      activeNodeCountReg := activeAfter
      when(activeAfter === 1.U) {
        outReg.nodeCount := 1.U
        outReg.rootIndex := 0.U
        outValidReg := true.B
        stateReg := sIdle
      }.otherwise {
        stateReg := sMerge
      }
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
      nextNodeReg := nextNodeAfter
      activeNodeCountReg := activeAfter
    }
  }

  // Combinational stable two-minimum selection over the active node set.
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
  * Builds one deterministic tree and atomically forks that record: one branch
  * is the public topology artifact and the other derives the codebook. The two
  * outputs may be consumed independently while sharing exactly one source of
  * tie ordering and topology truth.
  */
class BoundedHuffmanBuildArtifactBuilder(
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

  // The tree record is accepted by both branches in the same cycle.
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

object EmitBoundedHuffmanTreeBuilder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedHuffmanTreeBuilder(16, 64, 16, 16),
    Array("--target-dir", "build/bounded_huffman_tree_builder")
  )
}
