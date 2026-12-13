/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramPipelined
 *
 * - Inputs: cfg (SparseSymbolHistogramConfig), in (EntropySymbolBeat).
 * - Outputs: out (SparseSymbolHistogramRecord), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Two-phase timing candidate for a canonical sparse symbol histogram.
  *
  * The external record, configuration, framing, error, and backpressure
  * contracts match [[BoundedSparseSymbolHistogram]]. A valid input symbol is
  * first compared with the active sorted prefix and its match or insertion
  * index is registered. The following cycle commits one frequency increment
  * or sorted insertion. No later symbol is accepted until that commit, making
  * the initiation interval exactly two cycles.
  *
  * Separating associative lookup from the wide register update removes their
  * combined path at the cost of one reservation cycle per symbol. This module
  * remains a generic primitive; recipes may select it when clock margin is
  * more important than the baseline's one-symbol-per-cycle input rate.
  */
class BoundedSparseSymbolHistogramPipelined(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val frameIdBits: Int = 16,
    val useOneHotMatchCommit: Boolean = false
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

  // The registered reservation is the timing cut between lookup and commit.
  val pendingValidReg = RegInit(false.B)
  val pendingMatchReg = RegInit(false.B)
  val pendingIndexReg = RegInit(0.U(entryIndexBits.W))
  val pendingMatchOneHotReg = RegInit(0.U(maxEntries.W))
  val pendingSymbolReg = RegInit(0.U(symbolBits.W))
  val pendingLastReg = RegInit(false.B)

  val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U
  io.cfg.ready := !activeReg && !pendingValidReg && !outValidReg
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
  })(entryIndexBits - 1, 0)
  val selectedIndex = Mux(matchFound, matchIndex, insertionIndex)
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

  io.in.ready :=
    activeReg && !pendingValidReg && seenReg < symbolCountReg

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
    pendingValidReg := false.B
    if (useOneHotMatchCommit) {
      pendingMatchOneHotReg := 0.U
    }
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

  // Analyze and reserve one accepted input. Errors remain visible on the same
  // transfer cycle as the baseline and do not create a pending transaction.
  when(io.in.fire) {
    when(inputError) {
      activeReg := false.B
      seenReg := 0.U
      entryCountReg := 0.U
      pendingValidReg := false.B
    }.otherwise {
      pendingValidReg := true.B
      pendingMatchReg := matchFound
      pendingIndexReg := selectedIndex
      if (useOneHotMatchCommit) {
        pendingMatchOneHotReg := UIntToOH(selectedIndex, maxEntries)
      }
      pendingSymbolReg := io.in.bits.symbol
      pendingLastReg := expectedEnd
      seenReg := seenNext
    }
  }

  // Commit uses only registered lookup results. The input remains reserved
  // during this cycle, avoiding a read-after-write hazard for adjacent symbols.
  when(pendingValidReg) {
    pendingValidReg := false.B
    if (useOneHotMatchCommit) {
      pendingMatchOneHotReg := 0.U
    }
    when(pendingMatchReg) {
      if (useOneHotMatchCommit) {
      // This opt-in commit avoids rebuilding a binary-indexed
      // 128-way read/write mux on the frequency bank. The lookup phase owns
      // binary selection; every commit lane therefore sees only its local
      // enable and incrementer.
      for (index <- 0 until maxEntries) {
        when(pendingMatchOneHotReg(index)) {
          frequencyReg(index) := frequencyReg(index) + 1.U
        }
      }
      } else {
        frequencyReg(pendingIndexReg) :=
          frequencyReg(pendingIndexReg) + 1.U
      }
    }.otherwise {
      for (index <- 0 until maxEntries) {
        when(index.U === pendingIndexReg) {
          symbolReg(index) := pendingSymbolReg
          frequencyReg(index) := 1.U
        }
        if (index >= 1) {
          when(index.U > pendingIndexReg &&
              index.U <= entryCountReg) {
            symbolReg(index) := symbolReg(index - 1)
            frequencyReg(index) := frequencyReg(index - 1)
          }
        }
      }
      entryCountReg := entryCountReg + 1.U
    }
    when(pendingLastReg) {
      activeReg := false.B
      outValidReg := true.B
    }
  }
}

/** Emits the two-phase sparse histogram timing candidate. */
object EmitBoundedSparseSymbolHistogramPipelined extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedSparseSymbolHistogramPipelined(16, 64, 16),
    Array(
      "--target-dir",
      "build/bounded_sparse_symbol_histogram_pipelined"
    )
  )
}
