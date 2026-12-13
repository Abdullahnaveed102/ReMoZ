/*
 * ReMoZ | coding | SparseHuffmanEntropyBitCount
 *
 * - Inputs: histogram (SparseSymbolHistogramRecord), codebook (HuffmanCodebook).
 * - Outputs: out (SparseHuffmanEntropyBitCountResult), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Computes the exact encoded length of one sparse histogram/codebook pair.
  *
  * The two whole-frame records may arrive independently and are held until both
  * are present. Active entries are checked one per cycle for matching canonical
  * symbol order, nonzero frequency, and a bounded right-aligned code. The
  * resulting sum is held under backpressure and no malformed pair publishes a
  * partial count.
  *
  * This is deliberately format-neutral. BOH1 uses the result for its strict-
  * smaller fallback decision, while another bounded prefix-code pipeline may
  * use the same record to size storage before replaying any symbols.
  */
class SparseHuffmanEntropyBitCount(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxFrameSymbols <= Int.MaxValue - 1)
  require(maxEntries >= 1 && maxEntries <= maxFrameSymbols)
  require(
    BigInt(maxEntries) + math.min(8, maxEntries) - 1 <= Int.MaxValue
  )
  require(maxCodeBits >= 1)
  require(maxCodeBits <= Int.MaxValue - 1)
  require(BigInt(maxFrameSymbols) * maxCodeBits <= Int.MaxValue - 1)
  require(frameIdBits >= 1)

  private val entryIndexBits = math.max(1, log2Ceil(maxEntries))
  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val bitCountBits =
    log2Ceil(maxFrameSymbols * maxCodeBits + 1)
  private val maxEntropyBits = maxFrameSymbols * maxCodeBits
  private val SelectGroupSize = math.min(8, maxEntries)
  private val SelectLaneBits = math.max(1, log2Ceil(SelectGroupSize))
  private val SelectGroupCount =
    (maxEntries + SelectGroupSize - 1) / SelectGroupSize
  private val SelectGroupIndexBits =
    math.max(1, log2Ceil(SelectGroupCount))

  val io = IO(new Bundle {
    val histogram = Flipped(Decoupled(new SparseSymbolHistogramRecord(
      symbolBits, maxFrameSymbols, maxEntries, frameIdBits
    )))
    val codebook = Flipped(Decoupled(new HuffmanCodebook(
      symbolBits, maxFrameSymbols, maxEntries, maxCodeBits, frameIdBits
    )))
    val out = Decoupled(new SparseHuffmanEntropyBitCountResult(
      maxFrameSymbols, maxEntries, maxCodeBits, frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val histogramReg = Reg(new SparseSymbolHistogramRecord(
    symbolBits, maxFrameSymbols, maxEntries, frameIdBits
  ))
  val codebookReg = Reg(new HuffmanCodebook(
    symbolBits, maxFrameSymbols, maxEntries, maxCodeBits, frameIdBits
  ))
  val histogramHeldReg = RegInit(false.B)
  val codebookHeldReg = RegInit(false.B)
  val busyReg = RegInit(false.B)
  val selectPendingReg = RegInit(false.B)
  val entryLoadedReg = RegInit(false.B)
  val entryIndexReg = RegInit(0.U(entryIndexBits.W))
  val selectLaneIndexReg = RegInit(0.U(SelectLaneBits.W))
  val laneSymbolReg =
    Reg(Vec(SelectGroupSize, UInt(symbolBits.W)))
  val laneFrequencyReg =
    Reg(Vec(SelectGroupSize, UInt(symbolCountBits.W)))
  val laneCodeSymbolReg =
    Reg(Vec(SelectGroupSize, UInt(symbolBits.W)))
  val laneCodeReg =
    Reg(Vec(SelectGroupSize, UInt(maxCodeBits.W)))
  val laneBitLengthReg = Reg(Vec(
    SelectGroupSize, UInt(log2Ceil(maxCodeBits + 1).W)))
  val entrySymbolReg = Reg(UInt(symbolBits.W))
  val entryFrequencyReg = Reg(UInt(symbolCountBits.W))
  val entryCodeSymbolReg = Reg(UInt(symbolBits.W))
  val entryCodeReg = Reg(UInt(maxCodeBits.W))
  val entryBitLengthReg = Reg(UInt(log2Ceil(maxCodeBits + 1).W))
  val previousSymbolReg = Reg(UInt(symbolBits.W))
  val lastProcessedSymbolReg = Reg(UInt(symbolBits.W))
  val hasPreviousReg = RegInit(false.B)
  val lastEntryReg = RegInit(false.B)
  val frequencyAccReg = RegInit(0.U(symbolCountBits.W))
  val bitCountAccReg = RegInit(0.U(bitCountBits.W))
  val outReg = Reg(new SparseHuffmanEntropyBitCountResult(
    maxFrameSymbols, maxEntries, maxCodeBits, frameIdBits
  ))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  io.histogram.ready :=
    !busyReg && !outValidReg && !histogramHeldReg
  io.codebook.ready :=
    !busyReg && !outValidReg && !codebookHeldReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  errorValidReg := false.B

  when(io.histogram.fire) {
    histogramReg := io.histogram.bits
    histogramHeldReg := true.B
  }
  when(io.codebook.fire) {
    codebookReg := io.codebook.bits
    codebookHeldReg := true.B
  }
  when(io.out.fire) {
    outValidReg := false.B
  }

  val headerValid =
    histogramReg.frameId === codebookReg.frameId &&
      histogramReg.symbolCount === codebookReg.symbolCount &&
      histogramReg.symbolCount =/= 0.U &&
      histogramReg.symbolCount <= maxFrameSymbols.U &&
      histogramReg.entryCount === codebookReg.entryCount &&
      histogramReg.entryCount =/= 0.U &&
      histogramReg.entryCount <= maxEntries.U &&
      histogramReg.entryCount <= histogramReg.symbolCount

  when(!busyReg && !outValidReg &&
      histogramHeldReg && codebookHeldReg) {
    histogramHeldReg := false.B
    codebookHeldReg := false.B
    entryIndexReg := 0.U
    selectPendingReg := false.B
    entryLoadedReg := false.B
    lastProcessedSymbolReg := 0.U
    frequencyAccReg := 0.U
    bitCountAccReg := 0.U
    when(headerValid) {
      busyReg := true.B
    }.otherwise {
      errorValidReg := true.B
    }
  }

  val symbolsOrdered =
    !hasPreviousReg || previousSymbolReg < entrySymbolReg
  val codeFitsLength =
    (entryCodeReg >> entryBitLengthReg) === 0.U
  val entryValid =
    entryFrequencyReg =/= 0.U &&
      entryBitLengthReg =/= 0.U &&
      entryBitLengthReg <= maxCodeBits.U &&
      entrySymbolReg === entryCodeSymbolReg &&
      symbolsOrdered && codeFitsLength

  val frequencyNextWide =
    frequencyAccReg +& entryFrequencyReg
  val entryBitCount =
    entryFrequencyReg * entryBitLengthReg
  val bitCountNextWide =
    bitCountAccReg +& entryBitCount
  // Reject an out-of-range frequency prefix before it is narrowed. Every
  // accepted frequency and code length is positive and bounded, so this same
  // guard proves bitCount <= frequency * maxCodeBits <= maxEntropyBits without
  // placing a redundant wide comparison on the multiplier path.
  val frequencyPrefixInRange =
    frequencyNextWide <= histogramReg.symbolCount

  val totalsValid =
    frequencyNextWide === histogramReg.symbolCount &&
      bitCountNextWide >= histogramReg.symbolCount &&
      bitCountNextWide <= maxEntropyBits.U

  // A flat 128:1 record mux was the final routed BOH1 compressor path.
  // Register all eight lanes from the selected group, then choose one lane on
  // the following cycle. This reverse hierarchy halves the candidate register
  // bank used by the first attempt while preserving exact record arithmetic.
  val selectLaneIndex = entryIndexReg(SelectLaneBits - 1, 0)
  val selectGroupIndex = Wire(UInt(SelectGroupIndexBits.W))
  if (SelectGroupCount == 1) {
    selectGroupIndex := 0.U
  } else {
    selectGroupIndex :=
      entryIndexReg(entryIndexBits - 1, SelectLaneBits)
  }
  when(busyReg && !selectPendingReg && !entryLoadedReg) {
    for (lane <- 0 until SelectGroupSize) {
      val histogramSymbols = VecInit((0 until SelectGroupCount).map { group =>
        val index = group * SelectGroupSize + lane
        if (index < maxEntries) histogramReg.entries(index).symbol
        else 0.U(symbolBits.W)
      })
      val histogramFrequencies =
        VecInit((0 until SelectGroupCount).map { group =>
          val index = group * SelectGroupSize + lane
          if (index < maxEntries) histogramReg.entries(index).frequency
          else 0.U(symbolCountBits.W)
        })
      val codebookSymbols = VecInit((0 until SelectGroupCount).map { group =>
        val index = group * SelectGroupSize + lane
        if (index < maxEntries) codebookReg.entries(index).symbol
        else 0.U(symbolBits.W)
      })
      val codebookCodes = VecInit((0 until SelectGroupCount).map { group =>
        val index = group * SelectGroupSize + lane
        if (index < maxEntries) codebookReg.entries(index).code
        else 0.U(maxCodeBits.W)
      })
      val codebookLengths = VecInit((0 until SelectGroupCount).map { group =>
        val index = group * SelectGroupSize + lane
        if (index < maxEntries) codebookReg.entries(index).bitLength
        else 0.U(log2Ceil(maxCodeBits + 1).W)
      })
      laneSymbolReg(lane) := histogramSymbols(selectGroupIndex)
      laneFrequencyReg(lane) := histogramFrequencies(selectGroupIndex)
      laneCodeSymbolReg(lane) := codebookSymbols(selectGroupIndex)
      laneCodeReg(lane) := codebookCodes(selectGroupIndex)
      laneBitLengthReg(lane) := codebookLengths(selectGroupIndex)
    }
    selectLaneIndexReg := selectLaneIndex
    hasPreviousReg := entryIndexReg =/= 0.U
    // Widen before comparing with the count. When maxEntries is a power of
    // two, entryIndexReg cannot represent maxEntries itself; ordinary `+`
    // would wrap the final index (for example 63 + 1 -> 0) and loop forever.
    lastEntryReg := entryIndexReg +& 1.U === histogramReg.entryCount
    selectPendingReg := true.B
  }

  when(busyReg && selectPendingReg && !entryLoadedReg) {
    entrySymbolReg := laneSymbolReg(selectLaneIndexReg)
    entryFrequencyReg := laneFrequencyReg(selectLaneIndexReg)
    entryCodeSymbolReg := laneCodeSymbolReg(selectLaneIndexReg)
    entryCodeReg := laneCodeReg(selectLaneIndexReg)
    entryBitLengthReg := laneBitLengthReg(selectLaneIndexReg)
    previousSymbolReg := lastProcessedSymbolReg
    selectPendingReg := false.B
    entryLoadedReg := true.B
  }

  when(busyReg && entryLoadedReg) {
    when(!entryValid || !frequencyPrefixInRange) {
      busyReg := false.B
      selectPendingReg := false.B
      entryLoadedReg := false.B
      entryIndexReg := 0.U
      frequencyAccReg := 0.U
      bitCountAccReg := 0.U
      errorValidReg := true.B
    }.elsewhen(lastEntryReg) {
      busyReg := false.B
      entryLoadedReg := false.B
      entryIndexReg := 0.U
      frequencyAccReg := 0.U
      bitCountAccReg := 0.U
      when(totalsValid) {
        outReg.frameId := histogramReg.frameId
        outReg.symbolCount := histogramReg.symbolCount
        outReg.entryCount := histogramReg.entryCount
        outReg.bitCount := bitCountNextWide(bitCountBits - 1, 0)
        outValidReg := true.B
      }.otherwise {
        errorValidReg := true.B
      }
    }.otherwise {
      entryIndexReg := entryIndexReg + 1.U
      entryLoadedReg := false.B
      lastProcessedSymbolReg := entrySymbolReg
      frequencyAccReg :=
        frequencyNextWide(symbolCountBits - 1, 0)
      bitCountAccReg :=
        bitCountNextWide(bitCountBits - 1, 0)
    }
  }
}

object EmitSparseHuffmanEntropyBitCountUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanEntropyBitCount(
      symbolBits = 16,
      maxFrameSymbols = 4096,
      maxEntries = 128,
      maxCodeBits = 32
    ),
    Array("--target-dir", "build/sparse_huffman_entropy_bit_count_uint16")
  )
}
