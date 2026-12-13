/*
 * ReMoZ | shared / lz | LzGreedyTokenizer
 *
 * - Inputs: cfg (LzGreedyConfig), in (ByteBeat).
 * - Outputs: out (LzToken), result (FrameResult).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/**
  * Bounded format-neutral greedy LZ tokenizer.
  *
  * Source bytes and one candidate per searchable position are retained for the
  * frame. After loading, the controller greedily selects positions, schedules
  * byte comparisons through LzGreedyMatchExtender, and delegates canonical
  * literal/match formation to LzSequenceScheduler. Format-specific LZ4 and
  * Snappy serializers intentionally remain outside this module.
  */
class LzGreedyTokenizer(
    val maxFrameBytes: Int = 64,
    val maxLiteralBytes: Int = 8,
    val tableEntries: Int = 256,
    val minMatchLength: Int = 4,
    val moduleId: Int = 504,
    val useBlockRamCandidateTable: Boolean = false,
    val useBlockRamCandidateMetadata: Boolean = false,
    val useRegisteredCompareBoundary: Boolean = false,
    val useBlockRamSourceStorage: Boolean = false,
    val useRegisteredCandidateHashAddress: Boolean = true,
    val useCandidateResponseCaptureOverlap: Boolean = true,
    val compareSchedule:LzCompareSchedule=LzCompareSchedule.Serial,
    val chainMetadataMiss:Boolean=false,
    val candidateLoad:LzCandidateLoad=LzCandidateLoad.Original
) extends Module {
  def this(n:Int,l:Int,t:Int,min:Int,id:Int,table:Boolean,metadata:Boolean,reg:Boolean,src:Boolean,hash:Boolean,overlap:Boolean,s:LzCompareSchedule,chain:Boolean)=
    this(n,l,t,min,id,table,metadata,reg,src,hash,overlap,s,chain,LzCandidateLoad.Original)
  def this(n:Int,l:Int,t:Int,min:Int,id:Int,table:Boolean,metadata:Boolean,reg:Boolean,src:Boolean,hash:Boolean,overlap:Boolean,s:LzCompareSchedule)=
    this(n,l,t,min,id,table,metadata,reg,src,hash,overlap,s,false)
  require(!chainMetadataMiss || useBlockRamCandidateMetadata, "chained scans require synchronous per-position metadata")
  def this(n:Int,l:Int,t:Int,min:Int,id:Int,table:Boolean,metadata:Boolean,reg:Boolean,src:Boolean,hash:Boolean,overlap:Boolean)=
    this(n,l,t,min,id,table,metadata,reg,src,hash,overlap,LzCompareSchedule.Serial)
  require(maxFrameBytes >= 4 && isPow2(maxFrameBytes))
  require(maxLiteralBytes >= 1)
  require(tableEntries >= 2 && isPow2(tableEntries))
  require(minMatchLength >= 1 && minMatchLength <= 255)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val addressBits = log2Ceil(maxFrameBytes)

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new LzGreedyConfig))
    val in     = Flipped(Decoupled(new ByteBeat(1)))
    val out    = Decoupled(new LzToken(maxLiteralBytes))
    val result = Decoupled(new FrameResult(1))
  })

  val sIdle :: sConfigure :: sLoad :: sScan :: sScanWait :: sStartProbe :: sWaitDecision :: sSendTerminal :: sWaitDone :: Nil = Enum(9)
  val stateReg = RegInit(sIdle)

  val configReg = Reg(new LzGreedyConfig)
  val sourceBuffer = if (useBlockRamSourceStorage) None
    else Some(Reg(Vec(maxFrameBytes, UInt(8.W))))
  val sourceStore = if (useBlockRamSourceStorage)
    Some(Module(new LzSourceByteStore(maxFrameBytes, useBlockRam = true)))
  else None

  val receivedCountReg = RegInit(0.U(32.W))
  val scanCursorReg = RegInit(0.U(32.W))
  val scanEndReg = RegInit(0.U(32.W))
  val compareEndReg = RegInit(0.U(32.W))
  val hasWindowsReg = RegInit(false.B)
  val loadDoneReg = RegInit(false.B)
  val candidateDoneReg = RegInit(false.B)

  val windowConfigPendingReg = RegInit(false.B)
  val candidateConfigPendingReg = RegInit(false.B)
  val sequenceConfigPendingReg = RegInit(false.B)

  val resultReg = Reg(new FrameResult(1))
  val resultValidReg = RegInit(false.B)
  val internalResetReg = RegInit(false.B)

  internalResetReg := false.B

  val internalReset = reset.asBool || internalResetReg
  val windows = withReset(internalReset) {
    Module(new LzFourByteWindowAssembler(maxFrameBytes, minMatchLength,candidateLoad.windowHandoff))
  }
  val candidates = withReset(internalReset) {
    Module(new LzFourByteCandidateTableSelectable(
      tableEntries, useBlockRamCandidateTable,
      useRegisteredCandidateHashAddress,
      useCandidateResponseCaptureOverlap,candidateLoad.pipeline))
  }
  val candidateMetadata = withReset(internalReset) {
    Module(new LzCandidateMetadataStore(
      maxFrameBytes, useBlockRamCandidateMetadata))
  }
  val comparisons = withReset(internalReset) {
    Module(new LzSourceHistoryCompareScheduler(
      useRegisteredCompareBoundary,
      useSynchronousSourceRead = useBlockRamSourceStorage,compareSchedule=compareSchedule))
  }
  val extender = withReset(internalReset) {
    Module(new LzGreedyMatchExtender(minMatchLength))
  }
  val sequences = withReset(internalReset) {
    Module(new LzSequenceScheduler(
      maxFrameBytes, maxLiteralBytes, minMatchLength,
      useSynchronousSourceRead = useBlockRamSourceStorage))
  }

  def sourceByteAt(address: UInt): UInt = {
    val selected = sourceBuffer.get(address(addressBits - 1, 0))
    Mux(address < configReg.sourceBytes, selected, 0.U)
  }

  io.cfg.ready := stateReg === sIdle && !resultValidReg
  io.in.ready := stateReg === sLoad && windows.io.in.ready
  windows.io.in.valid := stateReg === sLoad && io.in.valid
  windows.io.in.bits := io.in.bits

  io.out.valid := sequences.io.out.valid
  io.out.bits := sequences.io.out.bits
  sequences.io.out.ready := io.out.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  windows.io.cfg.valid := windowConfigPendingReg
  windows.io.cfg.bits := configReg
  candidates.io.cfg.valid := candidateConfigPendingReg
  candidates.io.cfg.bits.frameId := configReg.frameId
  candidates.io.cfg.bits.maxOffset := configReg.maxOffset
  sequences.io.cfg.valid := sequenceConfigPendingReg
  sequences.io.cfg.bits := configReg

  when(windows.io.cfg.fire) {
    windowConfigPendingReg := false.B
  }
  when(candidates.io.cfg.fire) {
    candidateConfigPendingReg := false.B
  }
  when(sequences.io.cfg.fire) {
    sequenceConfigPendingReg := false.B
  }

  candidates.io.in.valid := windows.io.out.valid
  candidates.io.in.bits := windows.io.out.bits
  candidateMetadata.io.writeEnable := candidates.io.out.fire
  candidateMetadata.io.writeAddress :=
    candidates.io.out.bits.position(addressBits - 1, 0)
  candidateMetadata.io.writeData.matched := candidates.io.out.bits.matched
  candidateMetadata.io.writeData.candidatePosition :=
    candidates.io.out.bits.candidatePosition
  candidateMetadata.io.writeData.offset := candidates.io.out.bits.offset
  candidateMetadata.io.readEnable := false.B
  candidateMetadata.io.readAddress :=
    scanCursorReg(addressBits - 1, 0)
  windows.io.out.ready := candidates.io.in.ready
  candidates.io.out.ready := true.B
  windows.io.done.ready := true.B

  if (useBlockRamSourceStorage) {
    val store = sourceStore.get
    val comparisonRead = comparisons.io.currentReadEnable
    val sequenceRead = sequences.io.sourceReadEnable

    assert(!(comparisonRead && sequenceRead),
      "LzGreedyTokenizer source port A cannot compare and replay literals together")

    store.io.writeEnable := io.in.fire
    store.io.writeAddress := receivedCountReg(addressBits - 1, 0)
    store.io.writeData := io.in.bits.data(7, 0)
    store.io.readAEnable := comparisonRead || sequenceRead
    store.io.readAAddress := Mux(
      comparisonRead,
      comparisons.io.currentReadAddress(addressBits - 1, 0),
      sequences.io.sourceReadAddress(addressBits - 1, 0))
    store.io.readBEnable := comparisons.io.candidateReadEnable
    store.io.readBAddress :=
      comparisons.io.candidateReadAddress(addressBits - 1, 0)

    comparisons.io.currentReadData := store.io.readAData
    comparisons.io.candidateReadData := store.io.readBData
    comparisons.io.currentReadValid := store.io.readAValid
    comparisons.io.candidateReadValid := store.io.readBValid
    sequences.io.sourceReadData := store.io.readAData
    sequences.io.sourceReadValid := store.io.readAValid
  } else {
    comparisons.io.currentReadData :=
      sourceByteAt(comparisons.io.currentReadAddress)
    comparisons.io.candidateReadData :=
      sourceByteAt(comparisons.io.candidateReadAddress)
    comparisons.io.currentReadValid := true.B
    comparisons.io.candidateReadValid := true.B
    sequences.io.sourceReadData :=
      sourceByteAt(sequences.io.sourceReadAddress)
    sequences.io.sourceReadValid := true.B
  }
  if (useRegisteredCompareBoundary) {
    // The non-flowing typed queue cuts the measured comparison-to-extender
    // data/control path while preserving every ordered comparison beat.
    val compareBoundary = withReset(internalReset) {
      Module(new ElasticBuffer(new LzCompareBeat, entries = 1))
    }
    compareBoundary.io.in <> comparisons.io.out
    extender.io.in <> compareBoundary.io.out
  } else {
    extender.io.in.valid := comparisons.io.out.valid
    extender.io.in.bits := comparisons.io.out.bits
    comparisons.io.out.ready := extender.io.in.ready
  }

  comparisons.io.probe.valid := stateReg === sStartProbe &&
    (!useBlockRamSourceStorage.B || sequences.io.in.ready)
  comparisons.io.probe.bits.position := scanCursorReg
  comparisons.io.probe.bits.candidatePosition := candidateMetadata.io.readData.candidatePosition
  comparisons.io.probe.bits.offset := candidateMetadata.io.readData.offset
  comparisons.io.probe.bits.compareEndExclusive := compareEndReg

  sequences.io.in.valid := false.B
  sequences.io.in.bits.position := 0.U
  sequences.io.in.bits.offset := 0.U
  sequences.io.in.bits.length := 0.U
  sequences.io.in.bits.matched := false.B
  sequences.io.in.bits.lastDecision := false.B
  sequences.io.done.ready := !resultValidReg

  extender.io.out.ready := false.B

  when(io.cfg.fire) {
    val minimumSearch = io.cfg.bits.reservedTailBytes +& minMatchLength.U
    val capacityInvalid = io.cfg.bits.sourceBytes > maxFrameBytes.U
    val policyInvalid = io.cfg.bits.maxOffset === 0.U ||
      io.cfg.bits.searchLookaheadBytes < minimumSearch

    configReg := io.cfg.bits
    receivedCountReg := 0.U
    scanCursorReg := 0.U
    scanEndReg := io.cfg.bits.sourceBytes -
      io.cfg.bits.searchLookaheadBytes
    compareEndReg := io.cfg.bits.sourceBytes -
      io.cfg.bits.reservedTailBytes
    hasWindowsReg := io.cfg.bits.sourceBytes >=
      io.cfg.bits.searchLookaheadBytes
    loadDoneReg := false.B
    candidateDoneReg := io.cfg.bits.sourceBytes <
      io.cfg.bits.searchLookaheadBytes

    when(capacityInvalid || policyInvalid) {
      stateReg := sIdle
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := Mux(capacityInvalid,
        StreamStatus.CapacityExceeded, StreamStatus.UnsupportedConfig)
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.otherwise {
      windowConfigPendingReg := true.B
      candidateConfigPendingReg := io.cfg.bits.sourceBytes >=
        io.cfg.bits.searchLookaheadBytes
      sequenceConfigPendingReg := true.B
      stateReg := sConfigure
    }
  }

  when(stateReg === sConfigure &&
      !windowConfigPendingReg &&
      !candidateConfigPendingReg &&
      !sequenceConfigPendingReg) {
    stateReg := sLoad
  }

  when(io.in.fire) {
    if (!useBlockRamSourceStorage) {
      sourceBuffer.get(receivedCountReg(addressBits - 1, 0)) :=
        io.in.bits.data(7, 0)
    }
    receivedCountReg := receivedCountReg + 1.U
  }

  when(candidates.io.out.fire) {
    when(candidates.io.out.bits.frameEnd) {
      candidateDoneReg := true.B
      when(loadDoneReg) {
        scanCursorReg := 0.U
        stateReg := sScan
      }
    }
  }

  when(windows.io.done.fire) {
    loadDoneReg := true.B
    when(candidateDoneReg || !hasWindowsReg) {
      scanCursorReg := 0.U
      stateReg := sScan
    }
  }

  // The final window completion and final candidate can fire together. Their
  // registered flags therefore need an explicit following-cycle join.
  when(stateReg === sLoad && loadDoneReg &&
      (candidateDoneReg || !hasWindowsReg)) {
    scanCursorReg := 0.U
    stateReg := sScan
  }

  if (useBlockRamCandidateMetadata) {
    when(stateReg === sScan) {
      when(!hasWindowsReg) {
        stateReg := sSendTerminal
      }.otherwise {
        candidateMetadata.io.readEnable := true.B
        stateReg := sScanWait
      }
    }

    when(stateReg === sScanWait && candidateMetadata.io.readValid) {
      when(candidateMetadata.io.readData.matched) {
        stateReg := sStartProbe
      }.elsewhen(scanCursorReg === scanEndReg) {
        stateReg := sSendTerminal
      }.otherwise {
        scanCursorReg := scanCursorReg + 1.U
        if (chainMetadataMiss) {
          // All table writes preceded scanning. Once a miss is known, the
          // next cursor is certain: fetch now, without predicting past hits.
          // On a hit the synchronous RAM holds that exact record for the probe.
          candidateMetadata.io.readEnable := true.B
          candidateMetadata.io.readAddress := (scanCursorReg + 1.U)(addressBits-1,0)
        } else { stateReg := sScan }
      }
    }
  } else {
    when(stateReg === sScan) {
      candidateMetadata.io.readEnable := hasWindowsReg
      when(!hasWindowsReg) {
        stateReg := sSendTerminal
      }.elsewhen(candidateMetadata.io.readData.matched) {
        stateReg := sStartProbe
      }.elsewhen(scanCursorReg === scanEndReg) {
        stateReg := sSendTerminal
      }.otherwise {
        scanCursorReg := scanCursorReg + 1.U
      }
    }
  }

  when(stateReg === sStartProbe && comparisons.io.probe.fire) {
    stateReg := sWaitDecision
  }

  when(stateReg === sWaitDecision && extender.io.out.valid) {
    val nextCursor = extender.io.out.bits.position +
      extender.io.out.bits.length
    when(extender.io.out.bits.matched) {
      sequences.io.in.valid := true.B
      sequences.io.in.bits.position := extender.io.out.bits.position
      sequences.io.in.bits.offset := extender.io.out.bits.offset
      sequences.io.in.bits.length := extender.io.out.bits.length
      sequences.io.in.bits.matched := true.B
      sequences.io.in.bits.lastDecision := nextCursor > scanEndReg
      extender.io.out.ready := sequences.io.in.ready
      when(extender.io.out.fire) {
        scanCursorReg := nextCursor
        when(nextCursor > scanEndReg) {
          stateReg := sWaitDone
        }.otherwise {
          stateReg := sScan
        }
      }
    }.otherwise {
      extender.io.out.ready := true.B
      when(extender.io.out.fire) {
        when(scanCursorReg === scanEndReg) {
          stateReg := sSendTerminal
        }.otherwise {
          scanCursorReg := scanCursorReg + 1.U
          stateReg := sScan
        }
      }
    }
  }

  when(stateReg === sSendTerminal) {
    sequences.io.in.valid := true.B
    sequences.io.in.bits.position := configReg.sourceBytes
    sequences.io.in.bits.offset := 0.U
    sequences.io.in.bits.length := 0.U
    sequences.io.in.bits.matched := false.B
    sequences.io.in.bits.lastDecision := true.B
    when(sequences.io.in.fire) {
      stateReg := sWaitDone
    }
  }

  when(sequences.io.done.fire) {
    stateReg := sIdle
    resultReg.frameId := sequences.io.done.bits.frameId
    resultReg.status := StreamStatus.Success
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := configReg.sourceBytes
    resultReg.outputItems(0) := sequences.io.done.bits.tokenCount
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := sequences.io.done.bits.tokenCount
    resultValidReg := true.B
  }

  val anyInternalError = windows.io.error.valid ||
    candidates.io.error.valid ||
    comparisons.io.error.valid ||
    extender.io.error.valid ||
    sequences.io.error.valid
  val internalErrorStatus = Mux(windows.io.error.valid, windows.io.error.bits,
    Mux(candidates.io.error.valid, candidates.io.error.bits,
      Mux(comparisons.io.error.valid, comparisons.io.error.bits,
        Mux(extender.io.error.valid, extender.io.error.bits,
          sequences.io.error.bits))))

  when(anyInternalError && !resultValidReg) {
    stateReg := sIdle
    internalResetReg := true.B
    windowConfigPendingReg := false.B
    candidateConfigPendingReg := false.B
    sequenceConfigPendingReg := false.B
    resultReg.frameId := configReg.frameId
    resultReg.status := internalErrorStatus
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := receivedCountReg
    resultReg.outputItems(0) := 0.U
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := 0.U
    resultValidReg := true.B
  }
}

object EmitLzGreedyTokenizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzGreedyTokenizer(64, 8, 256, 4),
    Array("--target-dir", "build/lz_greedy_tokenizer")
  )
}

/** Emits the tokenizer with the scalable 4K block-RAM candidate table. */
object EmitLzGreedyTokenizerBlockRamCandidate4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzGreedyTokenizer(
      64, 8, 4096, 4, useBlockRamCandidateTable = true),
    Array("--target-dir", "build/lz_greedy_tokenizer_bram_candidate_4096")
  )
}

/** Emits the tokenizer with both scalable candidate stores in block RAM. */
object EmitLzGreedyTokenizerBlockRamStorage4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzGreedyTokenizer(
      64, 8, 4096, 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true
    ),
    Array("--target-dir", "build/lz_greedy_tokenizer_bram_storage_4096")
  )
}

/** Emits the scalable tokenizer with a registered comparison boundary. */
object EmitLzGreedyTokenizerRegisteredCompare4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzGreedyTokenizer(
      64, 8, 4096, 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true
    ),
    Array("--target-dir", "build/lz_greedy_tokenizer_registered_compare_4096")
  )
}

/** Emits the 4K tokenizer with candidate, metadata, and source storage in RAM. */
object EmitLzGreedyTokenizerBlockRamSource4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzGreedyTokenizer(
      4096, 8, 4096, 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true
    ),
    Array("--target-dir", "build/lz_greedy_tokenizer_bram_source_4096")
  )
}

/** Emits the production-storage tokenizer with the direct-hash II=3 table. */
object EmitLzGreedyTokenizerBlockRamSource4096Ii3 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzGreedyTokenizer(
      4096, 8, 4096, 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useRegisteredCandidateHashAddress = false
    ),
    Array("--target-dir",
      "build/lz_greedy_tokenizer_bram_source_4096_ii3")
  )
}
