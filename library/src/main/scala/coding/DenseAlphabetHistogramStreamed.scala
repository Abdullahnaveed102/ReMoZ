/*
 * ReMoZ | coding | DenseAlphabetHistogramStreamed
 *
 * - Inputs: cfg (SparseSymbolHistogramConfig), in (EntropySymbolBeat).
 * - Outputs: summary, out, error, busy.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * One-symbol-per-cycle histogram for a small, complete unsigned alphabet.
  *
  * Unlike the sorted sparse histogram, counting directly indexes one counter
  * and therefore never scans or shifts an active dictionary while ingesting a
  * frame. A bounded post-frame scan emits only nonzero symbol/frequency beats
  * in ascending-symbol order, so downstream sparse-Huffman consumers retain
  * the same narrow streamed contract and exact codebook ordering.
  *
  * This implementation intentionally targets complete alphabets small enough
  * for a register counter bank. It trades flip-flops and decode logic for a
  * deterministic initiation interval of one during counting.
  */
class DenseAlphabetHistogramStreamed(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val alphabetSize: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1 && symbolBits <= Int.MaxValue - 1)
  require(
    maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1
  )
  require(alphabetSize >= 2 && alphabetSize <= maxFrameSymbols)
  require(
    (alphabetSize & (alphabetSize - 1)) == 0 &&
      Integer.numberOfTrailingZeros(alphabetSize) == symbolBits
  )
  require(frameIdBits >= 1)

  private val SymbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val EntryCountBits = log2Ceil(alphabetSize + 1)
  private val EntryIndexBits = math.max(1, log2Ceil(alphabetSize))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseSymbolHistogramConfig(
      symbolBits, maxFrameSymbols, alphabetSize, frameIdBits
    )))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val summary = Decoupled(new SparseSymbolHistogramSummary(
      symbolBits, maxFrameSymbols, alphabetSize, frameIdBits
    ))
    val out = Decoupled(new SparseSymbolFrequencyBeat(
      symbolBits, maxFrameSymbols, alphabetSize
    ))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val Seq(
    sIdle,
    sClear,
    sAccept,
    sEmitSummary,
    sScanLoad,
    sScanCheck,
    sEmitEntry
  ) = Enum(7)
  private val stateReg = RegInit(sIdle)

  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val symbolCountReg = Reg(UInt(SymbolCountBits.W))
  private val seenReg = RegInit(0.U(SymbolCountBits.W))
  private val entryCountReg = RegInit(0.U(EntryCountBits.W))
  private val firstSymbolReg = RegInit(0.U(symbolBits.W))
  private val finalSymbolReg = RegInit(0.U(symbolBits.W))
  private val frequencies = RegInit(VecInit(
    Seq.fill(alphabetSize)(0.U(SymbolCountBits.W))
  ))

  private val clearIndexReg = RegInit(0.U(EntryIndexBits.W))
  private val scanIndexReg = RegInit(0.U(EntryIndexBits.W))
  private val emittedCountReg = RegInit(0.U(EntryCountBits.W))
  private val emitSymbolReg = Reg(UInt(symbolBits.W))
  private val emitFrequencyReg = Reg(UInt(SymbolCountBits.W))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  private val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U
  private val seenNext = seenReg + 1.U
  private val markerMalformed =
    io.in.bits.frameStart =/= (seenReg === 0.U) ||
      io.in.bits.frameEnd =/= (seenNext === symbolCountReg)

  io.cfg.ready := stateReg === sIdle
  io.in.ready := stateReg === sAccept
  io.summary.valid := stateReg === sEmitSummary
  io.summary.bits.frameId := frameIdReg
  io.summary.bits.symbolCount := symbolCountReg
  io.summary.bits.entryCount := entryCountReg
  io.summary.bits.symbolOffset := firstSymbolReg
  io.summary.bits.stateNum :=
    Cat(0.U(1.W), finalSymbolReg) -
      Cat(0.U(1.W), firstSymbolReg) + 2.U

  io.out.valid := stateReg === sEmitEntry
  io.out.bits.index := emittedCountReg(EntryIndexBits - 1, 0)
  io.out.bits.entry.symbol := emitSymbolReg
  io.out.bits.entry.frequency := emitFrequencyReg
  io.out.bits.frameStart := emittedCountReg === 0.U
  io.out.bits.frameEnd := emittedCountReg +& 1.U >= entryCountReg

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= sIdle
  errorValidReg := false.B

  private def abort(status: StreamStatus.Type): Unit = {
    stateReg := sIdle
    seenReg := 0.U
    entryCountReg := 0.U
    emittedCountReg := 0.U
    errorValidReg := true.B
    errorStatusReg := status
  }

  when(io.cfg.fire) {
    seenReg := 0.U
    entryCountReg := 0.U
    emittedCountReg := 0.U
    clearIndexReg := 0.U
    scanIndexReg := 0.U
    when(cfgInvalid) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      symbolCountReg := io.cfg.bits.symbolCount
      stateReg := sClear
    }
  }

  // Clear one counter per cycle rather than driving a frame-wide reset network.
  when(stateReg === sClear) {
    frequencies(clearIndexReg) := 0.U
    when(clearIndexReg === (alphabetSize - 1).U) {
      clearIndexReg := 0.U
      stateReg := sAccept
    }.otherwise {
      clearIndexReg := clearIndexReg + 1.U
    }
  }

  when(io.in.fire) {
    when(markerMalformed) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      val symbol = io.in.bits.symbol
      val oldFrequency = frequencies(symbol)
      frequencies(symbol) := oldFrequency + 1.U
      seenReg := seenNext
      when(oldFrequency === 0.U) {
        entryCountReg := entryCountReg + 1.U
        when(entryCountReg === 0.U || symbol < firstSymbolReg) {
          firstSymbolReg := symbol
        }
        when(entryCountReg === 0.U || symbol > finalSymbolReg) {
          finalSymbolReg := symbol
        }
      }
      when(seenNext === symbolCountReg) {
        stateReg := sEmitSummary
      }
    }
  }

  when(io.summary.fire) {
    scanIndexReg := 0.U
    emittedCountReg := 0.U
    stateReg := sScanLoad
  }

  // Search the complete alphabet after counting. Only nonzero entries cross
  // the public boundary, preserving canonical sparse ordering.
  // Register the indexed counter before it controls the scan state.
  when(stateReg === sScanLoad) {
    emitSymbolReg := scanIndexReg
    emitFrequencyReg := frequencies(scanIndexReg)
    stateReg := sScanCheck
  }
  when(stateReg === sScanCheck) {
    when(emitFrequencyReg =/= 0.U) {
      stateReg := sEmitEntry
    }.elsewhen(scanIndexReg === (alphabetSize - 1).U) {
      abort(StreamStatus.InternalError)
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
      stateReg := sScanLoad
    }
  }

  when(io.out.fire) {
    when(io.out.bits.frameEnd) {
      seenReg := 0.U
      entryCountReg := 0.U
      emittedCountReg := 0.U
      stateReg := sIdle
    }.otherwise {
      emittedCountReg := emittedCountReg + 1.U
      scanIndexReg := scanIndexReg + 1.U
      stateReg := sScanLoad
    }
  }
}

/** Emits the PEH1-sized dense-alphabet histogram candidate. */
object EmitDenseAlphabetHistogramStreamed4096x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DenseAlphabetHistogramStreamed(
      symbolBits = 7,
      maxFrameSymbols = 4096,
      alphabetSize = 128
    ),
    Array("--target-dir", "build/dense_alphabet_histogram_streamed_4096x128")
  )
}
