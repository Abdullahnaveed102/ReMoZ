/*
 * ReMoZ | sz3 | Sz3TraversalDecompressor
 *
 * - Inputs: cfg, index, unpredictable.
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.sz3
import modularhwcomp.families.sz3.Sz3DisplacementSchedule

import chisel3._
import chisel3.util._
import modularhwcomp.families.sz3.Sz3DecodedFrameReorderBuffer
import modularhwcomp.families.sz3.{
  HasSz3InverseTraversalArithmeticIO,
  Sz3Binary32InverseTraversalArithmetic,
  Sz3IntegerInverseTraversalArithmetic,
  Sz3InterpolationScheduler,
  Sz3ReconstructedValueBufferSelectable,
  Sz3VisitFeedbackAdapter
}
import modularhwcomp.protocol._
import modularhwcomp.infrastructure.ElasticBuffer

/**
  * Complete bounded sample-level inverse SZ3 interpolation traversal.
  *
  * Dense indices and sparse unpredictable values are consumed in interpolation
  * visit order. The baseline atomically commits every reconstruction to separate
  * feedback and ordered-output stores. The shared-store option retains those
  * values in synchronous feedback memory and reuses its read port for an ordered
  * drain after all visits commit. Its optional bounded prefetch restores a
  * one-sample-per-cycle output burst without adding a second frame array. The
  * dual-bank option separates feedback and drain ownership, allowing the next
  * traversal to begin while the previous frame drains. All architectures expose
  * identical ordered framing and recovery behavior.
  *
  * The explicit sparse-value count belongs to the later storage/framing layer;
  * this graph consumes a raw value exactly when an index-zero symbol requests
  * one and reports dense-stream marker violations through its result.
  */
class Sz3TraversalDecompressor(
    val maxSamples: Int = 64,
    val moduleId: Int = 471,
    val useSynchronousReconstructedBuffer: Boolean = false,
    val usePipelinedReconstructor: Boolean = false,
    val useRegisteredVisitHandoff: Boolean = false,
    val useExplicitBlockRamReconstructedBuffer: Boolean = false,
    val useSharedInverseValueStore: Boolean = false,
    val usePrefetchedSharedInverseValueStore: Boolean = false,
    val useDualBankSharedInverseValueStore: Boolean = false,
    val useBinary32Arithmetic: Boolean = false,
    val useRegisteredChildErrorHandoff: Boolean = false,
    val expediteExactPredictionScale: Boolean = false,
    val displacementSchedule:Sz3DisplacementSchedule=Sz3DisplacementSchedule.Serial
) extends Module {
  def this(n:Int,id:Int,sync:Boolean,pipe:Boolean,reg:Boolean,ram:Boolean,shared:Boolean,pref:Boolean,dual:Boolean,fp:Boolean,handoff:Boolean,fast:Boolean)=
    this(n,id,sync,pipe,reg,ram,shared,pref,dual,fp,handoff,fast,Sz3DisplacementSchedule.Serial)
  require(useBinary32Arithmetic || displacementSchedule==Sz3DisplacementSchedule.Serial)
  def this(n: Int, id: Int, sync: Boolean, pipe: Boolean, reg: Boolean,
      ram: Boolean, shared: Boolean, pref: Boolean, dual: Boolean, fp: Boolean, handoff: Boolean) =
    this(n, id, sync, pipe, reg, ram, shared, pref, dual, fp, handoff, false)
  require(!expediteExactPredictionScale || useBinary32Arithmetic,
    "exact prediction scaling is an IEEE binary32 arithmetic choice")
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(moduleId >= 0 && moduleId < (1 << 16))
  require(!useSharedInverseValueStore || useSynchronousReconstructedBuffer,
    "shared inverse storage requires the synchronous reconstructed buffer")
  require(!usePrefetchedSharedInverseValueStore || useSharedInverseValueStore,
    "prefetched inverse storage requires shared inverse storage")
  require(!useDualBankSharedInverseValueStore ||
    usePrefetchedSharedInverseValueStore,
    "dual-bank inverse storage requires prefetched shared storage")

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3TraversalCodecConfig(maxSamples)))
    val index = Flipped(Decoupled(new Sz3QuantizationIndex))
    val unpredictable =
      Flipped(Decoupled(new Sz3UnpredictableValue))
    val out = Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val scheduler = withReset(childReset) {
    Module(new Sz3InterpolationScheduler(maxSamples))
  }
  val bufferAbortCurrent = WireDefault(false.B)
  private val buffer =
    if (useDualBankSharedInverseValueStore) {
      Module(new Sz3ReconstructedValueBufferSelectable(
        maxSamples,
        useSynchronousMemory = useSynchronousReconstructedBuffer,
        useExplicitBlockRamValues =
          useExplicitBlockRamReconstructedBuffer,
        enableOrderedDrain = useSharedInverseValueStore,
        enableOrderedDrainPrefetch =
          usePrefetchedSharedInverseValueStore,
        enableDualBankOrderedDrain = true
      ))
    } else withReset(childReset) {
      Module(new Sz3ReconstructedValueBufferSelectable(
        maxSamples,
        useSynchronousMemory =
          useSynchronousReconstructedBuffer,
        useExplicitBlockRamValues =
          useExplicitBlockRamReconstructedBuffer,
        enableOrderedDrain =
          useSharedInverseValueStore,
        enableOrderedDrainPrefetch =
          usePrefetchedSharedInverseValueStore
      ))
    }
  buffer.abortCurrent := bufferAbortCurrent
  private val adapter = withReset(childReset) {
    Module(new Sz3VisitFeedbackAdapter(maxSamples))
  }
  private val arithmetic: Module with HasSz3InverseTraversalArithmeticIO =
    withReset(childReset) {
      if (useBinary32Arithmetic) {
        Module(new Sz3Binary32InverseTraversalArithmetic(maxSamples, expediteExactPredictionScale,displacementSchedule))
      } else {
        Module(new Sz3IntegerInverseTraversalArithmetic(
          maxSamples,
          usePipelinedReconstructor = usePipelinedReconstructor
        ))
      }
    }
  private val reorder =
    if (useSharedInverseValueStore) None
    else Some(withReset(childReset) {
      Module(new Sz3DecodedFrameReorderBuffer(maxSamples))
    })

  if (useRegisteredVisitHandoff) {
    // The scheduler visit is independent of reconstructed feedback once it has
    // been formed. A two-entry isolated-ready boundary cuts both data and
    // backpressure paths while preserving one-visit-per-cycle steady-state
    // throughput, visit order, and the buffer's outstanding-write rule.
    val visitHandoff = withReset(childReset) {
      Module(new ElasticBuffer(
        new Sz3InterpolationVisit(maxSamples), entries = 2,
        isolateReady = true))
    }
    visitHandoff.io.in <> scheduler.io.out
    buffer.io.visit <> visitHandoff.io.out
  } else {
    buffer.io.visit <> scheduler.io.out
  }
  adapter.io.in <> buffer.io.operands
  arithmetic.io.operands <> adapter.io.operands

  buffer.io.load.valid := false.B
  buffer.io.load.bits  := 0.U.asTypeOf(buffer.io.load.bits)

  adapter.io.feedback.valid := arithmetic.io.out.valid
  adapter.io.feedback.bits.value := arithmetic.io.out.bits.samples(0)
  adapter.io.feedback.bits.frameStart :=
    arithmetic.io.out.bits.frameStart
  adapter.io.feedback.bits.frameEnd :=
    arithmetic.io.out.bits.frameEnd
  arithmetic.io.out.ready := adapter.io.feedback.ready

  val dualCommitMetadataReady = WireDefault(true.B)
  val dualOutputMetadataValid = WireDefault(true.B)
  val dualOutputHold = WireDefault(false.B)

  if (useSharedInverseValueStore) {
    // The feedback store retains every reconstruction until its ordered drain,
    // so a second commit fork and sample array are unnecessary.
    if (useDualBankSharedInverseValueStore) {
      // The final feedback write and its result metadata are one transaction.
      // A full metadata queue therefore backpressures only that final commit.
      val finalWriteIntent =
        adapter.io.write.valid && adapter.io.write.bits.frameEnd
      val writeMayProceed =
        !finalWriteIntent || dualCommitMetadataReady
      buffer.io.write.valid :=
        adapter.io.write.valid && writeMayProceed
      buffer.io.write.bits := adapter.io.write.bits
      adapter.io.write.ready :=
        buffer.io.write.ready && writeMayProceed

      io.out.valid :=
        buffer.io.orderedOut.valid &&
          dualOutputMetadataValid && !dualOutputHold
      io.out.bits := buffer.io.orderedOut.bits
      buffer.io.orderedOut.ready :=
        io.out.ready && dualOutputMetadataValid && !dualOutputHold
    } else {
      buffer.io.write <> adapter.io.write
      io.out <> buffer.io.orderedOut
    }
  } else {
    val outputStore = reorder.get
    // Both state stores must observe exactly the same commit. Qualifying each
    // valid with the other sink's ready makes the fork an atomic transaction.
    buffer.io.write.valid :=
      adapter.io.write.valid && outputStore.io.commit.ready
    buffer.io.write.bits := adapter.io.write.bits
    outputStore.io.commit.valid :=
      adapter.io.write.valid && buffer.io.write.ready
    outputStore.io.commit.bits := adapter.io.write.bits
    adapter.io.write.ready :=
      buffer.io.write.ready && outputStore.io.commit.ready
    buffer.io.orderedOut.ready := false.B
    io.out <> outputStore.io.out
  }

  val activeReg           = RegInit(false.B)
  val resultValidReg      = RegInit(false.B)
  val schedulerCfgPending = RegInit(false.B)
  val bufferCfgPending    = RegInit(false.B)
  val reconCfgPending     = RegInit(false.B)
  val reorderCfgPending   = RegInit(false.B)
  val configReg           = Reg(new Sz3TraversalCodecConfig(maxSamples))
  val indexItemsReg       = RegInit(0.U(64.W))
  val rawItemsReg         = RegInit(0.U(64.W))
  val outputItemsReg      = RegInit(0.U(64.W))
  val dualDrainItemsReg   = RegInit(0.U(64.W))
  val resultReg           = Reg(new FrameResult(1))
  val deferredErrorValidReg = RegInit(false.B)
  val deferredErrorReg = Reg(new FrameResult(1))
  val dualMetadataRetire = WireDefault(false.B)
  val dualConfigOrderReady = WireDefault(true.B)
  val completedFrames =
    if (useDualBankSharedInverseValueStore)
      Some(Module(new Queue(new FrameResult(1), 2)))
    else None

  val boundSupported = if (useBinary32Arithmetic) {
    !io.cfg.bits.absErrorBound(31) &&
      io.cfg.bits.absErrorBound(30, 23) =/= "hff".U &&
      io.cfg.bits.absErrorBound(30, 0).orR
  } else {
    io.cfg.bits.absErrorBound =/= 0.U
  }
  val requestedConfigSupported =
    io.cfg.bits.sampleCount >= 1.U &&
      io.cfg.bits.sampleCount <= maxSamples.U &&
      boundSupported
  val finalFeedbackCommit =
    buffer.io.write.fire && buffer.io.write.bits.frameEnd

  if (useDualBankSharedInverseValueStore) {
    val queue = completedFrames.get
    dualCommitMetadataReady := queue.io.enq.ready
    dualOutputMetadataValid := queue.io.deq.valid
    dualOutputHold := resultValidReg
    dualConfigOrderReady :=
      requestedConfigSupported || !queue.io.deq.valid

    queue.io.enq.valid := finalFeedbackCommit
    queue.io.enq.bits.frameId := configReg.frameId
    queue.io.enq.bits.status := StreamStatus.Success
    queue.io.enq.bits.sourceId := moduleId.U
    queue.io.enq.bits.inputItems := indexItemsReg
    queue.io.enq.bits.outputItems(0) := configReg.sampleCount
    queue.io.enq.bits.outputBytes(0) := configReg.sampleCount << 2
    queue.io.enq.bits.blockCount := 0.U
    queue.io.deq.ready := dualMetadataRetire
  }

  io.cfg.ready := !activeReg && !resultValidReg &&
    !deferredErrorValidReg && dualConfigOrderReady &&
    !schedulerCfgPending && !bufferCfgPending &&
    !reconCfgPending && !reorderCfgPending

  scheduler.io.cfg.valid := schedulerCfgPending
  scheduler.io.cfg.bits.frameId := configReg.frameId
  scheduler.io.cfg.bits.sampleCount := configReg.sampleCount
  when(scheduler.io.cfg.fire) {
    schedulerCfgPending := false.B
  }

  buffer.io.cfg.valid := bufferCfgPending
  buffer.io.cfg.bits.frameId := configReg.frameId
  buffer.io.cfg.bits.sampleCount := configReg.sampleCount
  buffer.io.cfg.bits.preloadSource := false.B
  when(buffer.io.cfg.fire) {
    bufferCfgPending := false.B
  }

  arithmetic.io.cfg.valid := reconCfgPending
  arithmetic.io.cfg.bits.frameId := configReg.frameId
  arithmetic.io.cfg.bits.absErrorBound := configReg.absErrorBound
  when(arithmetic.io.cfg.fire) {
    reconCfgPending := false.B
  }

  if (!useSharedInverseValueStore) {
    val outputStore = reorder.get
    outputStore.io.cfg.valid := reorderCfgPending
    outputStore.io.cfg.bits.frameId := configReg.frameId
    outputStore.io.cfg.bits.sampleCount := configReg.sampleCount
    when(outputStore.io.cfg.fire) {
      reorderCfgPending := false.B
    }
  }

  val configured =
    !schedulerCfgPending && !bufferCfgPending &&
    !reconCfgPending && !reorderCfgPending


  arithmetic.io.index.valid := activeReg && configured && io.index.valid
  arithmetic.io.index.bits  := io.index.bits
  io.index.ready := activeReg && configured && arithmetic.io.index.ready

  arithmetic.io.unpredictable.valid :=
    activeReg && configured && io.unpredictable.valid
  arithmetic.io.unpredictable.bits := io.unpredictable.bits
  io.unpredictable.ready :=
    activeReg && configured && arithmetic.io.unpredictable.ready

  io.result.valid := resultValidReg
  io.result.bits  := resultReg
  when(io.result.fire) {
    if (useDualBankSharedInverseValueStore) {
      when(deferredErrorValidReg) {
        resultReg := deferredErrorReg
        resultValidReg := true.B
        deferredErrorValidReg := false.B
      }.otherwise {
        resultValidReg := false.B
      }
    } else {
      resultValidReg := false.B
    }
  }

  when(io.cfg.fire) {
    configReg      := io.cfg.bits
    indexItemsReg  := 0.U
    rawItemsReg    := 0.U
    outputItemsReg := 0.U

    when(requestedConfigSupported) {
      activeReg           := true.B
      schedulerCfgPending := true.B
      bufferCfgPending    := true.B
      reconCfgPending     := true.B
      reorderCfgPending   := (!useSharedInverseValueStore).B
    }.otherwise {
      activeReg           := false.B
      schedulerCfgPending := false.B
      bufferCfgPending    := false.B
      reconCfgPending     := false.B
      reorderCfgPending   := false.B
      resultReg.frameId        := io.cfg.bits.frameId
      resultReg.status         := StreamStatus.UnsupportedConfig
      resultReg.sourceId       := moduleId.U
      resultReg.inputItems     := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount     := 0.U
      resultValidReg := true.B
    }
  }

  val indexFire = io.index.fire
  val rawFire = io.unpredictable.fire
  val outputFire = io.out.fire
  val nextIndexItems = indexItemsReg + indexFire.asUInt
  val nextRawItems = rawItemsReg + rawFire.asUInt
  val nextOutputItems = outputItemsReg + outputFire.asUInt

  when(indexFire) {
    indexItemsReg := nextIndexItems
  }
  when(rawFire) {
    rawItemsReg := nextRawItems
  }

  if (useDualBankSharedInverseValueStore) {
    val queue = completedFrames.get
    val nextDrainItems = dualDrainItemsReg + outputFire.asUInt
    dualMetadataRetire := outputFire && io.out.bits.frameEnd

    when(finalFeedbackCommit) {
      assert(indexItemsReg === configReg.sampleCount,
        "completed feedback must account for every dense index")
      activeReg := false.B
    }

    when(outputFire) {
      dualDrainItemsReg := nextDrainItems
      when(io.out.bits.frameEnd) {
        assert(queue.io.deq.valid,
          "ordered output requires matching completion metadata")
        assert(nextDrainItems === queue.io.deq.bits.outputItems(0),
          "ordered output count must match its completed frame")
        resultReg := queue.io.deq.bits
        resultValidReg := true.B
        dualDrainItemsReg := 0.U
      }
    }
  } else {
    when(outputFire) {
      outputItemsReg := nextOutputItems
      when(io.out.bits.frameEnd) {
        assert(nextIndexItems === configReg.sampleCount)
        assert(nextOutputItems === configReg.sampleCount)
        activeReg := false.B
        resultReg.frameId        := configReg.frameId
        resultReg.status         := StreamStatus.Success
        resultReg.sourceId       := moduleId.U
        resultReg.inputItems     := nextIndexItems
        resultReg.outputItems(0) := nextOutputItems
        resultReg.outputBytes(0) := nextOutputItems << 2
        resultReg.blockCount     := 0.U
        resultValidReg := true.B
      }
    }
  }

  val reorderErrorValid = WireDefault(false.B)
  val reorderErrorStatus = WireDefault(StreamStatus.InternalError)
  if (!useSharedInverseValueStore) {
    reorderErrorValid := reorder.get.io.error.valid
    reorderErrorStatus := reorder.get.io.error.bits
  }

  val childErrorRaw =
    scheduler.io.error.valid ||
    buffer.io.error.valid ||
    adapter.io.error.valid ||
    arithmetic.io.error.valid ||
    reorderErrorValid
  val childStatusRaw = MuxCase(StreamStatus.InternalError, Seq(
    scheduler.io.error.valid   -> scheduler.io.error.bits,
    buffer.io.error.valid      -> buffer.io.error.bits,
    adapter.io.error.valid     -> adapter.io.error.bits,
    arithmetic.io.error.valid     -> arithmetic.io.error.bits,
    reorderErrorValid          -> reorderErrorStatus
  ))


  val selectedChildError: (Bool, StreamStatus.Type) =
    if (useRegisteredChildErrorHandoff) {
    // Capture each native error independently. This keeps child-local
    // validation out of both the priority selector and the dual-bank store's
    // high-fanout abort controls while preserving the exact reported status.
    val schedulerErrorReg = RegNext(
      activeReg && scheduler.io.error.valid, false.B)
    val bufferErrorReg = RegNext(
      activeReg && buffer.io.error.valid, false.B)
    val adapterErrorReg = RegNext(
      activeReg && adapter.io.error.valid, false.B)
    val arithmeticErrorReg = RegNext(
      activeReg && arithmetic.io.error.valid, false.B)
    val reorderErrorReg = RegNext(
      activeReg && reorderErrorValid, false.B)
    Seq(
      schedulerErrorReg,
      bufferErrorReg,
      adapterErrorReg,
      arithmeticErrorReg,
      reorderErrorReg
    ).foreach(dontTouch(_))

    val schedulerStatusReg = RegEnable(
      scheduler.io.error.bits,
      activeReg && scheduler.io.error.valid)
    val bufferStatusReg = RegEnable(
      buffer.io.error.bits,
      activeReg && buffer.io.error.valid)
    val adapterStatusReg = RegEnable(
      adapter.io.error.bits,
      activeReg && adapter.io.error.valid)
    val arithmeticStatusReg = RegEnable(
      arithmetic.io.error.bits,
      activeReg && arithmetic.io.error.valid)
    val reorderStatusReg = RegEnable(
      reorderErrorStatus,
      activeReg && reorderErrorValid)

    val errorValid = schedulerErrorReg || bufferErrorReg ||
      adapterErrorReg || arithmeticErrorReg || reorderErrorReg
    val errorStatus = MuxCase(StreamStatus.InternalError, Seq(
      schedulerErrorReg -> schedulerStatusReg,
      bufferErrorReg -> bufferStatusReg,
      adapterErrorReg -> adapterStatusReg,
      arithmeticErrorReg -> arithmeticStatusReg,
      reorderErrorReg -> reorderStatusReg
    ))
    (errorValid, errorStatus)
  } else {
    (childErrorRaw, childStatusRaw)
  }
  val childError = selectedChildError._1
  val childStatus = selectedChildError._2

  if (useDualBankSharedInverseValueStore) {
    bufferAbortCurrent := activeReg && childError
    when(activeReg && childError) {
      pipelineResetReg := true.B
      activeReg := false.B
      schedulerCfgPending := false.B
      bufferCfgPending    := false.B
      reconCfgPending     := false.B
      reorderCfgPending   := false.B
      assert(!deferredErrorValidReg,
        "only one failed compute frame may await ordered publication")

      val olderResultPending =
        resultValidReg || completedFrames.get.io.deq.valid
      when(olderResultPending) {
        deferredErrorReg.frameId        := configReg.frameId
        deferredErrorReg.status         := childStatus
        deferredErrorReg.sourceId       := moduleId.U
        deferredErrorReg.inputItems     := indexItemsReg
        deferredErrorReg.outputItems(0) := 0.U
        deferredErrorReg.outputBytes(0) := 0.U
        deferredErrorReg.blockCount     := 0.U
        deferredErrorValidReg := true.B
      }.otherwise {
        resultReg.frameId        := configReg.frameId
        resultReg.status         := childStatus
        resultReg.sourceId       := moduleId.U
        resultReg.inputItems     := indexItemsReg
        resultReg.outputItems(0) := 0.U
        resultReg.outputBytes(0) := 0.U
        resultReg.blockCount     := 0.U
        resultValidReg := true.B
      }
    }
  } else {
    when(activeReg && childError) {
      pipelineResetReg := true.B
      activeReg := false.B
      schedulerCfgPending := false.B
      bufferCfgPending    := false.B
      reconCfgPending     := false.B
      reorderCfgPending   := false.B
      resultReg.frameId        := configReg.frameId
      resultReg.status         := childStatus
      resultReg.sourceId       := moduleId.U
      resultReg.inputItems     := indexItemsReg
      resultReg.outputItems(0) := outputItemsReg
      resultReg.outputBytes(0) := outputItemsReg << 2
      resultReg.blockCount     := 0.U
      resultValidReg := true.B
    }
  }
}

/** Emits the first complete bounded SZ3 inverse traversal graph. */
object EmitSz3TraversalDecompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalDecompressor(64),
    Array("--target-dir", "build/sz3_traversal_decompressor")
  )
}

/** Emits the inverse traversal with synchronous feedback-value storage. */
object EmitSz3TraversalDecompressorSyncReconstructedBuffer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalDecompressor(
      64,
      useSynchronousReconstructedBuffer = true
    ),
    Array(
      "--target-dir",
      "build/sz3_traversal_decompressor_sync_reconstructed_buffer"
    )
  )
}

/** Emits synchronous feedback storage with registered reconstruction arithmetic. */
object EmitSz3TraversalDecompressorSyncBufferPipelinedReconstructor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalDecompressor(
      64,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true
    ),
    Array("--target-dir",
      "build/sz3_traversal_decompressor_sync_buffer_pipelined_reconstructor")
  )
}

/** Emits all measured inverse timing cuts, including a registered visit request. */
object EmitSz3TraversalDecompressorFrequencyCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalDecompressor(
      64,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true
    ),
    Array("--target-dir",
      "build/sz3_traversal_decompressor_frequency_candidate")
  )
}

/** Emits the frequency recipe with one shared feedback/output value store. */
object EmitSz3TraversalDecompressorSharedValueStoreCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalDecompressor(
      64,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true
    ),
    Array("--target-dir",
      "build/sz3_traversal_decompressor_shared_value_store_candidate")
  )
}

/** Emits shared inverse storage with a credit-backed ordered-read prefetch. */
object EmitSz3TraversalDecompressorPrefetchedSharedValueStoreCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalDecompressor(
      64,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true
    ),
    Array("--target-dir",
      "build/sz3_traversal_decompressor_prefetched_shared_value_store_candidate")
  )
}

/** Emits the selected inverse traversal with production-depth value BRAMs. */
object EmitSz3TraversalDecompressorDualBankExplicitBlockRam4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalDecompressor(
      4096,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true
    ),
    Array(
      "--target-dir",
      "build/sz3_traversal_decompressor_dual_bank_explicit_bram_4096"
    )
  )
}

/** Emits ping-pong feedback/output stores for overlapped inverse frames. */
object EmitSz3TraversalDecompressorDualBankSharedValueStoreCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalDecompressor(
      64,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true
    ),
    Array("--target-dir",
      "build/sz3_traversal_decompressor_dual_bank_shared_value_store_candidate")
  )
}
