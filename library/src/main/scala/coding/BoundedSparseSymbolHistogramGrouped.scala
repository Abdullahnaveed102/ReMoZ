/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramGrouped
 *
 * - Inputs: cfg (SparseSymbolHistogramConfig), in (EntropySymbolBeat).
 * - Outputs: out (SparseSymbolHistogramRecord), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Canonical sparse histogram with a bounded parallel lookup group.
  *
  * The externally visible configuration, symbol stream, canonical sorted
  * record, error, and backpressure behavior match the other bounded sparse
  * histogram implementations. Internally, entries are arranged as small
  * register banks. The first bank is searched while a symbol is accepted and
  * later banks are searched one per cycle; inserts shift one registered entry
  * at a time. This keeps lookup fan-in bounded by `groupSize` without returning
  * to the one-entry-at-a-time scan of the timing-oriented iterative baseline.
  *
  * `groupSize` is an implementation tradeoff only. It must be a power of two
  * and divide `maxEntries`; changing it cannot change the emitted histogram.
  */
class BoundedSparseSymbolHistogramGrouped(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val groupSize: Int = 8,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1)
  require(maxEntries >= 2 && maxEntries <= maxFrameSymbols)
  require(maxEntries <= (BigInt(1) << symbolBits))
  require(groupSize >= 2 && isPow2(groupSize))
  require(groupSize < maxEntries && maxEntries % groupSize == 0)
  require(frameIdBits >= 1)

  private val SymbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val EntryCountBits = log2Ceil(maxEntries + 1)
  private val EntryIndexBits = math.max(1, log2Ceil(maxEntries))
  private val LaneBits = log2Ceil(groupSize)
  private val GroupCount = maxEntries / groupSize
  private val GroupIndexBits = math.max(1, log2Ceil(GroupCount))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseSymbolHistogramConfig(
      symbolBits, maxFrameSymbols, maxEntries, frameIdBits)))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new SparseSymbolHistogramRecord(
      symbolBits, maxFrameSymbols, maxEntries, frameIdBits))
    val error = Valid(StreamStatus())
  })

  private val Seq(
    sIdle,
    sAccept,
    sScan,
    sShiftRead,
    sShiftWrite,
    sWriteMatch,
    sWriteInsert
  ) = Enum(7)
  private val stateReg = RegInit(sIdle)

  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val symbolCountReg = Reg(UInt(SymbolCountBits.W))
  private val seenReg = RegInit(0.U(SymbolCountBits.W))
  private val entryCountReg = RegInit(0.U(EntryCountBits.W))
  private val symbolReg = RegInit(VecInit(Seq.fill(GroupCount)(
    VecInit(Seq.fill(groupSize)(0.U(symbolBits.W))))))
  private val frequencyReg = RegInit(VecInit(Seq.fill(GroupCount)(
    VecInit(Seq.fill(groupSize)(0.U(SymbolCountBits.W))))))

  private val scanGroupReg = RegInit(0.U(GroupIndexBits.W))
  private val pendingIndexReg = RegInit(0.U(EntryIndexBits.W))
  private val pendingSymbolReg = Reg(UInt(symbolBits.W))
  private val pendingLastReg = RegInit(false.B)
  private val shiftSourceIndexReg = RegInit(0.U(EntryIndexBits.W))
  private val shiftSymbolReg = Reg(UInt(symbolBits.W))
  private val shiftFrequencyReg = Reg(UInt(SymbolCountBits.W))
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  private def groupOf(index: UInt): UInt =
    (index >> LaneBits)(GroupIndexBits - 1, 0)
  private def laneOf(index: UInt): UInt = index(LaneBits - 1, 0)

  private def finishPending(): Unit = {
    when(pendingLastReg) {
      stateReg := sIdle
      outValidReg := true.B
    }.otherwise {
      stateReg := sAccept
    }
  }

  private def abort(status: StreamStatus.Type): Unit = {
    stateReg := sIdle
    seenReg := 0.U
    entryCountReg := 0.U
    outValidReg := false.B
    errorValidReg := true.B
    errorStatusReg := status
  }

  private val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U
  io.cfg.ready := stateReg === sIdle && !outValidReg
  io.in.ready := stateReg === sAccept
  io.out.valid := outValidReg
  io.out.bits.frameId := frameIdReg
  io.out.bits.symbolCount := symbolCountReg
  io.out.bits.entryCount := entryCountReg
  for (index <- 0 until maxEntries) {
    val group = index / groupSize
    val lane = index % groupSize
    val active = index.U < entryCountReg
    io.out.bits.entries(index).symbol :=
      Mux(active, symbolReg(group)(lane), 0.U)
    io.out.bits.entries(index).frequency :=
      Mux(active, frequencyReg(group)(lane), 0.U)
  }
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.cfg.fire) {
    seenReg := 0.U
    entryCountReg := 0.U
    outValidReg := false.B
    when(cfgInvalid) {
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      symbolCountReg := io.cfg.bits.symbolCount
      stateReg := sAccept
    }
  }

  private val seenNext = seenReg + 1.U
  private val markerMalformed =
    io.in.bits.frameStart =/= (seenReg === 0.U) ||
      io.in.bits.frameEnd =/= (seenNext === symbolCountReg)
  private val firstMatches = VecInit((0 until groupSize).map { lane =>
    lane.U < entryCountReg &&
      symbolReg(0)(lane) === io.in.bits.symbol
  }).asUInt
  private val firstGreater = VecInit((0 until groupSize).map { lane =>
    lane.U < entryCountReg &&
      symbolReg(0)(lane) > io.in.bits.symbol
  }).asUInt
  private val firstMatchFound = firstMatches.orR
  private val firstGreaterFound = firstGreater.orR
  private val firstMatchLane = PriorityEncoder(firstMatches)
  private val firstGreaterLane = PriorityEncoder(firstGreater)
  private val firstGroupIsLast = entryCountReg <= groupSize.U
  private val dictionaryFull = entryCountReg === maxEntries.U

  // Search group zero on the acceptance cycle. Common low-symbol repeats keep
  // the same two-cycle accept/commit cadence as the fully associative design.
  when(io.in.fire) {
    when(markerMalformed) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      pendingSymbolReg := io.in.bits.symbol
      pendingLastReg := seenNext === symbolCountReg
      seenReg := seenNext
      when(entryCountReg === 0.U) {
        pendingIndexReg := 0.U
        stateReg := sWriteInsert
      }.elsewhen(firstMatchFound) {
        pendingIndexReg := firstMatchLane
        stateReg := sWriteMatch
      }.elsewhen(firstGreaterFound) {
        when(dictionaryFull) {
          abort(StreamStatus.CapacityExceeded)
        }.otherwise {
          pendingIndexReg := firstGreaterLane
          shiftSourceIndexReg :=
            (entryCountReg - 1.U)(EntryIndexBits - 1, 0)
          stateReg := sShiftRead
        }
      }.elsewhen(firstGroupIsLast) {
        when(dictionaryFull) {
          abort(StreamStatus.CapacityExceeded)
        }.otherwise {
          pendingIndexReg := entryCountReg(EntryIndexBits - 1, 0)
          stateReg := sWriteInsert
        }
      }.otherwise {
        scanGroupReg := 1.U
        stateReg := sScan
      }
    }
  }

  private val scanBase =
    (scanGroupReg << LaneBits)(EntryIndexBits - 1, 0)
  private val scanMatches = VecInit((0 until groupSize).map { lane =>
    val index = scanBase + lane.U
    index < entryCountReg &&
      symbolReg(scanGroupReg)(lane) === pendingSymbolReg
  }).asUInt
  private val scanGreater = VecInit((0 until groupSize).map { lane =>
    val index = scanBase + lane.U
    index < entryCountReg &&
      symbolReg(scanGroupReg)(lane) > pendingSymbolReg
  }).asUInt
  private val scanMatchFound = scanMatches.orR
  private val scanGreaterFound = scanGreater.orR
  private val scanMatchLane = PriorityEncoder(scanMatches)
  private val scanGreaterLane = PriorityEncoder(scanGreater)
  private val scanGroupIsLast =
    scanBase +& groupSize.U >= entryCountReg

  when(stateReg === sScan) {
    when(scanMatchFound) {
      pendingIndexReg := scanBase + scanMatchLane
      stateReg := sWriteMatch
    }.elsewhen(scanGreaterFound) {
      when(dictionaryFull) {
        abort(StreamStatus.CapacityExceeded)
      }.otherwise {
        pendingIndexReg := scanBase + scanGreaterLane
        shiftSourceIndexReg :=
          (entryCountReg - 1.U)(EntryIndexBits - 1, 0)
        stateReg := sShiftRead
      }
    }.elsewhen(scanGroupIsLast) {
      when(dictionaryFull) {
        abort(StreamStatus.CapacityExceeded)
      }.otherwise {
        pendingIndexReg := entryCountReg(EntryIndexBits - 1, 0)
        stateReg := sWriteInsert
      }
    }.otherwise {
      scanGroupReg := scanGroupReg + 1.U
    }
  }

  private val shiftSourceGroup = groupOf(shiftSourceIndexReg)
  private val shiftSourceLane = laneOf(shiftSourceIndexReg)
  private val shiftSourceSymbols = VecInit((0 until groupSize).map { lane =>
    symbolReg(shiftSourceGroup)(lane)
  })
  private val shiftSourceFrequencies = VecInit((0 until groupSize).map { lane =>
    frequencyReg(shiftSourceGroup)(lane)
  })
  when(stateReg === sShiftRead) {
    shiftSymbolReg := shiftSourceSymbols(shiftSourceLane)
    shiftFrequencyReg := shiftSourceFrequencies(shiftSourceLane)
    stateReg := sShiftWrite
  }

  private val shiftDestinationIndex = shiftSourceIndexReg + 1.U
  private val shiftDestinationGroup = groupOf(shiftDestinationIndex)
  private val shiftDestinationLane = laneOf(shiftDestinationIndex)
  when(stateReg === sShiftWrite) {
    for (lane <- 0 until groupSize) {
      when(shiftDestinationLane === lane.U) {
        symbolReg(shiftDestinationGroup)(lane) := shiftSymbolReg
        frequencyReg(shiftDestinationGroup)(lane) := shiftFrequencyReg
      }
    }
    when(shiftSourceIndexReg === pendingIndexReg) {
      stateReg := sWriteInsert
    }.otherwise {
      shiftSourceIndexReg := shiftSourceIndexReg - 1.U
      stateReg := sShiftRead
    }
  }

  private val pendingGroup = groupOf(pendingIndexReg)
  private val pendingLane = laneOf(pendingIndexReg)
  when(stateReg === sWriteMatch) {
    for (lane <- 0 until groupSize) {
      when(pendingLane === lane.U) {
        frequencyReg(pendingGroup)(lane) :=
          frequencyReg(pendingGroup)(lane) + 1.U
      }
    }
    finishPending()
  }

  when(stateReg === sWriteInsert) {
    for (lane <- 0 until groupSize) {
      when(pendingLane === lane.U) {
        symbolReg(pendingGroup)(lane) := pendingSymbolReg
        frequencyReg(pendingGroup)(lane) := 1.U
      }
    }
    entryCountReg := entryCountReg + 1.U
    finishPending()
  }
}

object EmitBoundedSparseSymbolHistogramGrouped extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedSparseSymbolHistogramGrouped(16, 4096, 128, 16),
    Array("--target-dir", "build/bounded_sparse_symbol_histogram_grouped")
  )
}
