/*
 * ReMoZ | coding | BoundedSparseSymbolHistogram
 *
 * - Inputs: cfg (SparseSymbolHistogramConfig), in (EntropySymbolBeat).
 * - Outputs: out (SparseSymbolHistogramRecord), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Counts a bounded frame into a sorted sparse `(symbol, frequency)` record.
  *
  * Absolute symbols are retained, so a small number of values may be spread
  * across the complete numeric domain without allocating the intervening
  * range. New symbols are inserted in ascending order; repeated symbols update
  * their existing lane. More than `maxEntries` distinct values is reported as
  * a capacity error and the partial frame is discarded.
  *
  * This insertion-shift register implementation is the correctness baseline.
  * A RAM-backed associative counter may later implement the same canonical
  * record contract without changing downstream entropy modules.
  */
class BoundedSparseSymbolHistogram(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxEntries >= 1 && maxEntries <= maxFrameSymbols)
  require(maxEntries <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val entryCountBits = log2Ceil(maxEntries + 1)
  private val entryIndexBits = math.max(1, log2Ceil(maxEntries))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseSymbolHistogramConfig(
      symbolBits,
      maxFrameSymbols,
      maxEntries,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new SparseSymbolHistogramRecord(
      symbolBits,
      maxFrameSymbols,
      maxEntries,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val activeReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val frameIdReg = Reg(UInt(frameIdBits.W))
  val symbolCountReg = Reg(UInt(symbolCountBits.W))
  val seenReg = RegInit(0.U(symbolCountBits.W))
  val entryCountReg = RegInit(0.U(entryCountBits.W))
  val symbolReg =
    RegInit(VecInit(Seq.fill(maxEntries)(0.U(symbolBits.W))))
  val frequencyReg =
    RegInit(VecInit(Seq.fill(maxEntries)(0.U(symbolCountBits.W))))

  val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U
  io.cfg.ready := !activeReg && !outValidReg
  val cfgError = io.cfg.fire && cfgInvalid

  val activeMatches = VecInit((0 until maxEntries).map { index =>
    index.U < entryCountReg &&
      symbolReg(index) === io.in.bits.symbol
  })
  val matchFound = activeMatches.asUInt.orR
  val matchIndex =
    PriorityEncoder(activeMatches.asUInt)(entryIndexBits - 1, 0)
  val insertionIndex = PopCount((0 until maxEntries).map { index =>
    index.U < entryCountReg &&
      symbolReg(index) < io.in.bits.symbol
  })
  val distinctCapacityError =
    !matchFound && entryCountReg === maxEntries.U

  val seenNext = seenReg + 1.U
  val expectedStart = seenReg === 0.U
  val expectedEnd = seenNext === symbolCountReg
  val markerError =
    io.in.bits.frameStart =/= expectedStart ||
      io.in.bits.frameEnd =/= expectedEnd
  val inputError =
    io.in.fire && (markerError || distinctCapacityError)

  io.in.ready := activeReg && seenReg < symbolCountReg

  io.error.valid := cfgError || inputError
  io.error.bits := Mux(
    cfgError,
    StreamStatus.UnsupportedConfig,
    Mux(
      distinctCapacityError,
      StreamStatus.CapacityExceeded,
      StreamStatus.ProtocolViolation
    )
  )

  io.out.valid := outValidReg
  io.out.bits.frameId := frameIdReg
  io.out.bits.symbolCount := symbolCountReg
  io.out.bits.entryCount := entryCountReg
  for (index <- 0 until maxEntries) {
    val active = index.U < entryCountReg
    io.out.bits.entries(index).symbol :=
      Mux(active, symbolReg(index), 0.U)
    io.out.bits.entries(index).frequency :=
      Mux(active, frequencyReg(index), 0.U)
  }

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.cfg.fire) {
    seenReg := 0.U
    entryCountReg := 0.U
    for (index <- 0 until maxEntries) {
      symbolReg(index) := 0.U
      frequencyReg(index) := 0.U
    }
    when(cfgInvalid) {
      activeReg := false.B
    }.otherwise {
      activeReg := true.B
      frameIdReg := io.cfg.bits.frameId
      symbolCountReg := io.cfg.bits.symbolCount
    }
  }

  when(io.in.fire) {
    when(inputError) {
      activeReg := false.B
      seenReg := 0.U
      entryCountReg := 0.U
    }.otherwise {
      when(matchFound) {
        frequencyReg(matchIndex) := frequencyReg(matchIndex) + 1.U
      }.otherwise {
        for (index <- 0 until maxEntries) {
          when(index.U === insertionIndex) {
            symbolReg(index) := io.in.bits.symbol
            frequencyReg(index) := 1.U
          }
          if (index >= 1) {
            when(index.U > insertionIndex &&
                index.U <= entryCountReg) {
              symbolReg(index) := symbolReg(index - 1)
              frequencyReg(index) := frequencyReg(index - 1)
            }
          }
        }
        entryCountReg := entryCountReg + 1.U
      }
      seenReg := seenNext
      when(expectedEnd) {
        activeReg := false.B
        outValidReg := true.B
      }
    }
  }
}

object EmitBoundedSparseSymbolHistogram extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedSparseSymbolHistogram(16, 64, 16),
    Array("--target-dir", "build/bounded_sparse_symbol_histogram")
  )
}
