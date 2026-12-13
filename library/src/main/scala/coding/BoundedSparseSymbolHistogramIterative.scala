/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramIterative
 *
 * - Inputs: cfg (SparseSymbolHistogramConfig), in (EntropySymbolBeat).
 * - Outputs: out (SparseSymbolHistogramRecord), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Timing-oriented canonical sparse histogram with iterative lookup and insert.
  *
  * The module preserves the exact sorted sparse record produced by
  * [[BoundedSparseSymbolHistogram]], but examines one active entry per cycle
  * and shifts one lane per cycle for a new symbol. Match updates and inserts
  * therefore touch only one selected lane instead of driving every entry from
  * one associative decision. This is intended for large dictionaries where a
  * short physical path is more important than a fixed per-symbol initiation
  * interval.
  *
  * Configuration clears one lane per cycle. An accepted symbol is held while
  * the active prefix is scanned; a matching frequency update then takes one
  * cycle, while a sorted insertion may also take up to the active-entry count
  * in shift cycles. Capacity errors are reported after the scan proves that a
  * full dictionary has no matching symbol. Framing, ordering, frequencies,
  * inactive zero lanes, backpressure, and recovery remain exact.
  */
class BoundedSparseSymbolHistogramIterative(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxFrameSymbols <= Int.MaxValue - 1)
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

  val Seq(
    sIdle,
    sClear,
    sAccept,
    sScanLoad,
    sScanCheck,
    sShift,
    sWriteMatch,
    sWriteInsert
  ) = Enum(8)
  val stateReg = RegInit(sIdle)

  val frameIdReg = Reg(UInt(frameIdBits.W))
  val symbolCountReg = Reg(UInt(symbolCountBits.W))
  val seenReg = RegInit(0.U(symbolCountBits.W))
  val entryCountReg = RegInit(0.U(entryCountBits.W))
  val symbolReg =
    RegInit(VecInit(Seq.fill(maxEntries)(0.U(symbolBits.W))))
  val frequencyReg =
    RegInit(VecInit(Seq.fill(maxEntries)(0.U(symbolCountBits.W))))

  val clearIndexReg = RegInit(0.U(entryIndexBits.W))
  val scanIndexReg = RegInit(0.U(entryIndexBits.W))
  val scanSymbolReg = RegInit(0.U(symbolBits.W))
  val scanLastReg = RegInit(false.B)
  val shiftSourceIndexReg = RegInit(0.U(entryIndexBits.W))
  val pendingIndexReg = RegInit(0.U(entryIndexBits.W))
  val pendingSymbolReg = RegInit(0.U(symbolBits.W))
  val pendingLastReg = RegInit(false.B)

  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.InternalError)

  val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U

  io.cfg.ready := stateReg === sIdle && !outValidReg
  io.in.ready := stateReg === sAccept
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
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  errorValidReg := false.B
  when(io.out.fire) {
    outValidReg := false.B
  }

  def abort(status: StreamStatus.Type): Unit = {
    stateReg := sIdle
    seenReg := 0.U
    entryCountReg := 0.U
    outValidReg := false.B
    errorValidReg := true.B
    errorStatusReg := status
  }

  def finishPending(): Unit = {
    when(pendingLastReg) {
      stateReg := sIdle
      outValidReg := true.B
    }.otherwise {
      stateReg := sAccept
    }
  }

  when(io.cfg.fire) {
    seenReg := 0.U
    entryCountReg := 0.U
    clearIndexReg := 0.U
    outValidReg := false.B
    when(cfgInvalid) {
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      symbolCountReg := io.cfg.bits.symbolCount
      stateReg := sClear
    }
  }

  when(stateReg === sClear) {
    symbolReg(clearIndexReg) := 0.U
    frequencyReg(clearIndexReg) := 0.U
    when(clearIndexReg === (maxEntries - 1).U) {
      clearIndexReg := 0.U
      stateReg := sAccept
    }.otherwise {
      clearIndexReg := clearIndexReg + 1.U
    }
  }

  val seenNext = seenReg + 1.U
  val markerMalformed =
    io.in.bits.frameStart =/= (seenReg === 0.U) ||
      io.in.bits.frameEnd =/= (seenNext === symbolCountReg)

  when(io.in.fire) {
    when(markerMalformed) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      pendingSymbolReg := io.in.bits.symbol
      pendingLastReg := seenNext === symbolCountReg
      pendingIndexReg := 0.U
      scanIndexReg := 0.U
      seenReg := seenNext
      when(entryCountReg === 0.U) {
        stateReg := sWriteInsert
      }.otherwise {
        stateReg := sScanLoad
      }
    }
  }

  // Register the indexed symbol read before compare/control. The production
  // 128-entry BOH1 route otherwise fed the scan index back through a flat
  // symbol mux and comparison into its own enable in one cycle.
  when(stateReg === sScanLoad) {
    scanSymbolReg := symbolReg(scanIndexReg)
    scanLastReg := scanIndexReg +& 1.U === entryCountReg
    stateReg := sScanCheck
  }

  when(stateReg === sScanCheck) {
    val scanMatches = scanSymbolReg === pendingSymbolReg
    val insertBefore = pendingSymbolReg < scanSymbolReg
    val dictionaryFull = entryCountReg === maxEntries.U

    when(scanMatches) {
      pendingIndexReg := scanIndexReg
      stateReg := sWriteMatch
    }.elsewhen(insertBefore) {
      when(dictionaryFull) {
        abort(StreamStatus.CapacityExceeded)
      }.otherwise {
        pendingIndexReg := scanIndexReg
        shiftSourceIndexReg :=
          (entryCountReg - 1.U)(entryIndexBits - 1, 0)
        stateReg := sShift
      }
    }.elsewhen(scanLastReg) {
      when(dictionaryFull) {
        abort(StreamStatus.CapacityExceeded)
      }.otherwise {
        pendingIndexReg := entryCountReg(entryIndexBits - 1, 0)
        stateReg := sWriteInsert
      }
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
      stateReg := sScanLoad
    }
  }

  when(stateReg === sShift) {
    val shiftDestination = shiftSourceIndexReg +& 1.U
    symbolReg(shiftDestination(entryIndexBits - 1, 0)) :=
      symbolReg(shiftSourceIndexReg)
    frequencyReg(shiftDestination(entryIndexBits - 1, 0)) :=
      frequencyReg(shiftSourceIndexReg)
    when(shiftSourceIndexReg === pendingIndexReg) {
      stateReg := sWriteInsert
    }.otherwise {
      shiftSourceIndexReg := shiftSourceIndexReg - 1.U
    }
  }

  when(stateReg === sWriteMatch) {
    frequencyReg(pendingIndexReg) :=
      frequencyReg(pendingIndexReg) + 1.U
    finishPending()
  }

  when(stateReg === sWriteInsert) {
    symbolReg(pendingIndexReg) := pendingSymbolReg
    frequencyReg(pendingIndexReg) := 1.U
    entryCountReg := entryCountReg + 1.U
    finishPending()
  }
}

/** Small reusable boundary for standalone lint and physical characterization. */
object EmitBoundedSparseSymbolHistogramIterative extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedSparseSymbolHistogramIterative(16, 64, 16),
    Array(
      "--target-dir",
      "build/bounded_sparse_symbol_histogram_iterative"
    )
  )
}
