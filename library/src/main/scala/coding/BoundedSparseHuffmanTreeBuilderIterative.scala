/*
 * ReMoZ | coding | BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated,
 *   BoundedSparseHuffmanTreeBuilderIterative
 *
 * - Input: in (SparseSymbolHistogramRecord).
 * - Outputs: out (HuffmanTreeRecord), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Timing-oriented sparse Huffman tree builder with iterative minimum search.
  *
  * This module preserves the exact tree record and stable
  * `(frequency, creation index)` ordering of
  * [[BoundedSparseHuffmanTreeBuilder]]. Instead of selecting both minimum live
  * nodes through one combinational chain, it examines one existing node per
  * cycle, registers the best two candidates, and performs the merge in a
  * separate cycle.
  *
  * The tradeoff is intentional: a full 16-leaf tree takes about 376 build
  * cycles, but tree construction occurs once per frame. The short scan step is
  * intended to support a much higher system clock without changing any
  * serialized tree or codebook derived from the result.
  */
class BoundedSparseHuffmanTreeBuilderIterative(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16,
    val validateInput: Boolean = true,
    val scanWidth: Int = 1
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSymbols)
  require(maxCodeEntries <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  require(scanWidth >= 1 && isPow2(scanWidth))
  require(scanWidth <= maxNodes)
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

  val sIdle :: sLoadLeaves :: sScan :: sMerge :: Nil = Enum(4)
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

  val loadIndexReg = RegInit(0.U(entryIndexBits.W))
  val scanNodeReg = RegInit(0.U(nodeIndexBits.W))
  val nextNodeReg = RegInit(0.U(nodeCountBits.W))
  val activeNodeCountReg = RegInit(0.U(entryCountBits.W))

  val firstValidReg = RegInit(false.B)
  val firstFrequencyReg = RegInit(0.U(symbolCountBits.W))
  val firstIndexReg = RegInit(0.U(nodeIndexBits.W))
  val secondValidReg = RegInit(false.B)
  val secondFrequencyReg = RegInit(0.U(symbolCountBits.W))
  val secondIndexReg = RegInit(0.U(nodeIndexBits.W))

  // Direct users retain the baseline's immediate validation contract. A
  // composed timing recipe may disable this only behind the reusable iterative
  // validator, avoiding duplicate wide checks at the registered boundary.
  val incomingInvalid = if (validateInput) {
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
    io.in.bits.symbolCount === 0.U ||
      io.in.bits.symbolCount > maxFrameSymbols.U ||
      io.in.bits.entryCount === 0.U ||
      io.in.bits.entryCount > maxCodeEntries.U ||
      !lanesCanonical ||
      frequencySum =/= io.in.bits.symbolCount
  } else {
    // The trusted mode is private to a wrapper that performs the same checks.
    false.B
  }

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
      loadIndexReg := 0.U
      scanNodeReg := 0.U
      nextNodeReg := 0.U
      activeNodeCountReg := 0.U
      firstValidReg := false.B
      secondValidReg := false.B
      stateReg := sLoadLeaves
    }
  }

  when(stateReg === sLoadLeaves) {
    val entry = histogramReg.entries(loadIndexReg)
    nodeFrequencyReg(loadIndexReg) := entry.frequency
    nodeLiveReg(loadIndexReg) := true.B
    outReg.nodes(loadIndexReg).terminal := true.B
    outReg.nodes(loadIndexReg).symbol := entry.symbol

    when(loadIndexReg === histogramReg.entryCount - 1.U) {
      nextNodeReg := histogramReg.entryCount
      activeNodeCountReg := histogramReg.entryCount
      when(histogramReg.entryCount === 1.U) {
        outReg.nodeCount := 1.U
        outReg.rootIndex := 0.U
        outValidReg := true.B
        stateReg := sIdle
      }.otherwise {
        scanNodeReg := 0.U
        firstValidReg := false.B
        secondValidReg := false.B
        stateReg := sScan
      }
    }.otherwise {
      loadIndexReg := loadIndexReg + 1.U
    }
  }

  // Preserve the original scalar datapath exactly when `scanWidth == 1`.
  // This elaboration-time branch prevents grouped-only range logic from
  // weakening the matched control used in the physical comparison.
  if (scanWidth == 1) {
    when(stateReg === sScan) {
      val candidateValid = nodeLiveReg(scanNodeReg)
      val candidateFrequency = nodeFrequencyReg(scanNodeReg)
      val beforeFirst =
        candidateValid &&
          (!firstValidReg ||
            candidateFrequency < firstFrequencyReg ||
            (candidateFrequency === firstFrequencyReg &&
              scanNodeReg < firstIndexReg))
      val beforeSecond =
        candidateValid && !beforeFirst &&
          (!secondValidReg ||
            candidateFrequency < secondFrequencyReg ||
            (candidateFrequency === secondFrequencyReg &&
              scanNodeReg < secondIndexReg))

      when(beforeFirst) {
        secondValidReg := firstValidReg
        secondFrequencyReg := firstFrequencyReg
        secondIndexReg := firstIndexReg
        firstValidReg := true.B
        firstFrequencyReg := candidateFrequency
        firstIndexReg := scanNodeReg
      }.elsewhen(beforeSecond) {
        secondValidReg := true.B
        secondFrequencyReg := candidateFrequency
        secondIndexReg := scanNodeReg
      }

      val lastExistingNode =
        (nextNodeReg - 1.U)(nodeIndexBits - 1, 0)
      when(scanNodeReg === lastExistingNode) {
        stateReg := sMerge
      }.otherwise {
        scanNodeReg := scanNodeReg + 1.U
      }
    }
  } else {
    // Grouped candidates fold consecutive nodes into the registered best two.
    // Lanes are visited in increasing creation order and use the exact stable
    // `(frequency, creation index)` comparator of the scalar architecture.
    when(stateReg === sScan) {
      var foldedFirstValid: Bool = firstValidReg
      var foldedFirstFrequency: UInt = firstFrequencyReg
      var foldedFirstIndex: UInt = firstIndexReg
      var foldedSecondValid: Bool = secondValidReg
      var foldedSecondFrequency: UInt = secondFrequencyReg
      var foldedSecondIndex: UInt = secondIndexReg

      for (lane <- 0 until scanWidth) {
        val rawIndex = scanNodeReg +& lane.U
        val candidateIndex = rawIndex(nodeIndexBits - 1, 0)
        val candidateValid =
          rawIndex < nextNodeReg && nodeLiveReg(candidateIndex)
        val candidateFrequency = nodeFrequencyReg(candidateIndex)
        val beforeFirst =
          candidateValid &&
            (!foldedFirstValid ||
              candidateFrequency < foldedFirstFrequency ||
              (candidateFrequency === foldedFirstFrequency &&
                candidateIndex < foldedFirstIndex))
        val beforeSecond =
          candidateValid && !beforeFirst &&
            (!foldedSecondValid ||
              candidateFrequency < foldedSecondFrequency ||
              (candidateFrequency === foldedSecondFrequency &&
                candidateIndex < foldedSecondIndex))

        val nextFirstValid = Mux(beforeFirst, true.B, foldedFirstValid)
        val nextFirstFrequency =
          Mux(beforeFirst, candidateFrequency, foldedFirstFrequency)
        val nextFirstIndex = Mux(beforeFirst, candidateIndex, foldedFirstIndex)
        val nextSecondValid =
          Mux(beforeFirst, foldedFirstValid,
            Mux(beforeSecond, true.B, foldedSecondValid))
        val nextSecondFrequency =
          Mux(beforeFirst, foldedFirstFrequency,
            Mux(beforeSecond, candidateFrequency, foldedSecondFrequency))
        val nextSecondIndex =
          Mux(beforeFirst, foldedFirstIndex,
            Mux(beforeSecond, candidateIndex, foldedSecondIndex))

        foldedFirstValid = nextFirstValid
        foldedFirstFrequency = nextFirstFrequency
        foldedFirstIndex = nextFirstIndex
        foldedSecondValid = nextSecondValid
        foldedSecondFrequency = nextSecondFrequency
        foldedSecondIndex = nextSecondIndex
      }

      firstValidReg := foldedFirstValid
      firstFrequencyReg := foldedFirstFrequency
      firstIndexReg := foldedFirstIndex
      secondValidReg := foldedSecondValid
      secondFrequencyReg := foldedSecondFrequency
      secondIndexReg := foldedSecondIndex

      val nextScanNode = scanNodeReg +& scanWidth.U
      when(nextScanNode >= nextNodeReg) {
        stateReg := sMerge
      }.otherwise {
        scanNodeReg := nextScanNode(nodeIndexBits - 1, 0)
      }
    }
  }

  when(stateReg === sMerge) {
    assert(firstValidReg && secondValidReg)
    val parentIndex = nextNodeReg(nodeIndexBits - 1, 0)
    val parentFrequency = firstFrequencyReg + secondFrequencyReg

    assert(parentFrequency <= maxFrameSymbols.U)
    nodeLiveReg(firstIndexReg) := false.B
    nodeLiveReg(secondIndexReg) := false.B
    nodeFrequencyReg(parentIndex) := parentFrequency
    nodeLiveReg(parentIndex) := true.B
    outReg.nodes(parentIndex).terminal := false.B
    outReg.nodes(parentIndex).symbol := 0.U
    outReg.nodes(parentIndex).leftValid := true.B
    outReg.nodes(parentIndex).leftIndex := firstIndexReg
    outReg.nodes(parentIndex).rightValid := true.B
    outReg.nodes(parentIndex).rightIndex := secondIndexReg
    nextNodeReg := nextNodeReg + 1.U
    activeNodeCountReg := activeNodeCountReg - 1.U

    when(activeNodeCountReg === 2.U) {
      outReg.nodeCount := nextNodeReg + 1.U
      outReg.rootIndex := parentIndex
      outValidReg := true.B
      stateReg := sIdle
    }.otherwise {
      scanNodeReg := 0.U
      firstValidReg := false.B
      secondValidReg := false.B
      stateReg := sScan
    }
  }
}


/**
  * Atomically forks an iterative-built tree to the public topology output and
  * the reusable tree-to-codebook converter.
  *
  * This is the same external contract as
  * [[BoundedSparseHuffmanBuildArtifactBuilder]], allowing composed recipes to
  * select latency-oriented or frequency-oriented tree construction without
  * changing downstream tree or codebook modules.
  */
class BoundedSparseHuffmanBuildArtifactBuilderIterative(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16,
    val scanWidth: Int = 1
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

  val treeBuilder = Module(new BoundedSparseHuffmanTreeBuilderIterative(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits,
    scanWidth = scanWidth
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

/**
  * Timing-oriented sparse Huffman artifact builder with iterative validation.
  *
  * The validator is the sole untrusted-record boundary. The downstream tree
  * builder therefore disables its duplicate combinational check, but preserves
  * the exact iterative merge, tree artifact, codebook, stalls, and status
  * behavior of the checked composition.
  */
class BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16,
    val useParentTableConverter: Boolean = false,
    val trustCanonicalHistogram: Boolean = false,
    val scanWidth: Int = 1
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

  val treeBuilder = Module(new BoundedSparseHuffmanTreeBuilderIterative(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits,
    validateInput = false,
    scanWidth = scanWidth
  ))
  // Common wires keep the public artifact contract independent of the
  // converter architecture selected at elaboration time.
  val converterInReady = Wire(Bool())
  val converterOutValid = Wire(Bool())
  val converterOutBits = Wire(new HuffmanCodebook(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    frameIdBits
  ))
  val converterError = Wire(Valid(StreamStatus()))

  if (useParentTableConverter) {
    // The validator and deterministic builder are the sole untrusted boundary,
    // so repeating the converter's wide tree check would add logic but no
    // protection in this composition.
    val converter = Module(new HuffmanTreeToCodebookParentTable(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits,
      validateInput = false
    ))
    converter.io.in.valid := treeBuilder.io.out.valid && io.tree.ready
    converter.io.in.bits := treeBuilder.io.out.bits
    converterInReady := converter.io.in.ready
    converterOutValid := converter.io.out.valid
    converterOutBits := converter.io.out.bits
    converter.io.out.ready := io.codebook.ready
    converterError := converter.io.error
  } else {
    val converter = Module(new HuffmanTreeToCodebook(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    ))
    converter.io.in.valid := treeBuilder.io.out.valid && io.tree.ready
    converter.io.in.bits := treeBuilder.io.out.bits
    converterInReady := converter.io.in.ready
    converterOutValid := converter.io.out.valid
    converterOutBits := converter.io.out.bits
    converter.io.out.ready := io.codebook.ready
    converterError := converter.io.error
  }

  // Strict validation remains the public default. A closed composition may
  // bypass only this duplicate record scan when its direct producer is the
  // canonical bounded histogram module, which already owns symbol ordering,
  // active-lane, count, and frequency-sum construction.
  val validatorError = Wire(Valid(StreamStatus()))
  if (trustCanonicalHistogram) {
    treeBuilder.io.in <> io.in
    validatorError.valid := false.B
    validatorError.bits := StreamStatus.InternalError
  } else {
    val validator = Module(new BoundedSparseHistogramRecordValidator(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    ))
    validator.io.in <> io.in
    treeBuilder.io.in <> validator.io.out
    validatorError := validator.io.error
  }
  io.tree.valid := treeBuilder.io.out.valid && converterInReady
  io.tree.bits := treeBuilder.io.out.bits
  treeBuilder.io.out.ready := io.tree.ready && converterInReady

  io.codebook.valid := converterOutValid
  io.codebook.bits := converterOutBits
  val errors = Seq(
    validatorError,
    treeBuilder.io.error,
    converterError
  )
  io.error.valid := errors.map(_.valid).reduce(_ || _)
  io.error.bits := MuxCase(
    StreamStatus.InternalError,
    errors.map(error => error.valid -> error.bits)
  )
}


/** Emits the iterative sparse Huffman tree timing candidate. */
object EmitBoundedSparseHuffmanTreeBuilderIterative extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedSparseHuffmanTreeBuilderIterative(16, 64, 16),
    Array(
      "--target-dir",
      "build/bounded_sparse_huffman_tree_builder_iterative"
    )
  )
}
