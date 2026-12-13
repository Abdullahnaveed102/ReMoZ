/*
 * ReMoZ | sz3 | Sz3TraversalCompressor
 *
 * - Inputs: cfg (Sz3TraversalCodecConfig), in (SampleBeat).
 * - Outputs: index (Sz3QuantizationIndex), unpredictable (Sz3UnpredictableValue), result
 *   (FrameResult).
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.families.sz3.Sz3QuantizedSampleSplitter
import modularhwcomp.families.sz3.{
  HasSz3ForwardTraversalArithmeticIO,
  Sz3Binary32ForwardTraversalArithmetic,
  Sz3IntegerForwardTraversalArithmetic,
  Sz3InterpolationScheduler,
  Sz3ReconstructedValueBufferSelectable,
  Sz3VisitFeedbackAdapter
}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/**
  * Complete bounded sample-level forward SZ3 interpolation traversal.
  *
  * A source frame is preloaded, visited in reference order, predicted from
  * already reconstructed neighbours, quantized, and split into one dense index
  * stream plus a sparse unpredictable-value stream. Reconstructed values feed
  * back through a one-visit reservation before the scheduler may advance.
  *
  * This top intentionally stops at algorithmic streams. Section headers, count
  * fields, and byte packing are independent format modules to be composed in a
  * later layer.
  */
class Sz3TraversalCompressor(
    val maxSamples: Int = 64,
    val moduleId: Int = 470,
    val useIterativeQuantizer: Boolean = false,
    val useRegisteredVisitHandoff: Boolean = false,
    val useSynchronousReconstructedBuffer: Boolean = false,
    val useExplicitBlockRamReconstructedBuffer: Boolean = false,
    val useParallelReconstructedBufferReads: Boolean = false,
    val useDualPortReconstructedBufferReads: Boolean = false,
    val useBinary32Arithmetic: Boolean = false,
    val maxPredictableIndices: Int = 0,
    val expediteExactPredictionScale: Boolean = false,
    val portableNativeDecode: Boolean = false
) extends Module {
  // Retain the original JVM constructor for precompiled library consumers.
  def this(n: Int, id: Int, iq: Boolean, reg: Boolean, sync: Boolean,
      ram: Boolean, par: Boolean, dual: Boolean, fp: Boolean, indices: Int) =
    this(n, id, iq, reg, sync, ram, par, dual, fp, indices, false, false)
  def this(n: Int, id: Int, iq: Boolean, reg: Boolean, sync: Boolean,
      ram: Boolean, par: Boolean, dual: Boolean, fp: Boolean, indices: Int, fast: Boolean) =
    this(n, id, iq, reg, sync, ram, par, dual, fp, indices, fast, false)
  require(!portableNativeDecode || useBinary32Arithmetic, "native portability guard requires FP32")
  require(!expediteExactPredictionScale || useBinary32Arithmetic,
    "exact prediction scaling is an IEEE binary32 arithmetic choice")
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(maxPredictableIndices >= 0 && maxPredictableIndices <= 127)
  require(moduleId >= 0 && moduleId < (1 << 16))
  require(!useExplicitBlockRamReconstructedBuffer ||
    useSynchronousReconstructedBuffer,
    "explicit reconstructed-value BRAM requires synchronous storage")
  require(!useParallelReconstructedBufferReads ||
    useSynchronousReconstructedBuffer,
    "parallel reconstructed-value reads require synchronous storage")
  require(!useDualPortReconstructedBufferReads ||
    useExplicitBlockRamReconstructedBuffer,
    "dual-port reconstructed-value reads require explicit storage")

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3TraversalCodecConfig(maxSamples)))
    val in  = Flipped(Decoupled(
      new SampleBeat(1, Sz3IntConstants.SampleBits)))
    val index         = Decoupled(new Sz3QuantizationIndex)
    val unpredictable = Decoupled(new Sz3UnpredictableValue)
    val result        = Decoupled(new FrameResult(2))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val scheduler = withReset(childReset) {
    Module(new Sz3InterpolationScheduler(maxSamples))
  }
  private val buffer = withReset(childReset) {
    Module(new Sz3ReconstructedValueBufferSelectable(
      maxSamples,
      useSynchronousMemory =
        useSynchronousReconstructedBuffer,
      useExplicitBlockRamValues =
        useExplicitBlockRamReconstructedBuffer,
      enableParallelFeedbackReads =
        useParallelReconstructedBufferReads,
      enableDualPortFeedbackReads =
        useDualPortReconstructedBufferReads
    ))
  }
  buffer.abortCurrent := false.B
  private val adapter = withReset(childReset) {
    Module(new Sz3VisitFeedbackAdapter(maxSamples))
  }
  private val arithmetic: Module with HasSz3ForwardTraversalArithmeticIO =
    withReset(childReset) {
      if (useBinary32Arithmetic) {
        Module(new Sz3Binary32ForwardTraversalArithmetic(
          maxSamples,
          maxPredictableIndices = maxPredictableIndices,
          expediteExactPredictionScale = expediteExactPredictionScale,
          portableNativeDecode = portableNativeDecode
        ))
      } else {
        Module(new Sz3IntegerForwardTraversalArithmetic(
          maxSamples,
          useIterativeQuantizer = useIterativeQuantizer
        ))
      }
    }
  private val splitter = withReset(childReset) {
    Module(new Sz3QuantizedSampleSplitter)
  }

  if (useRegisteredVisitHandoff) {
    // The scheduler computes an entire visit record from traversal state.
    // A two-entry isolated-ready boundary cuts both data and backpressure
    // paths without changing visit order or steady-state visit throughput.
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
  arithmetic.io.in <> adapter.io.operands
  if (useBinary32Arithmetic) {
    // The bounded binary32 profile carries a wider arithmetic graph and a
    // frame-local index palette.  Preserve the native Sz3QuantizedSample
    // contract while cutting its routing-dominated path into the reserving
    // splitter.  The isolated-ready two-entry handoff changes only latency:
    // records, frame markers, ordering, and feedback completion are unchanged.
    val quantizedHandoff = withReset(childReset) {
      Module(new ElasticBuffer(
        new Sz3QuantizedSample, entries = 2, isolateReady = true))
    }
    quantizedHandoff.io.in <> arithmetic.io.out
    splitter.io.in <> quantizedHandoff.io.out
  } else {
    splitter.io.in <> arithmetic.io.out
  }
  adapter.io.feedback <> splitter.io.feedback
  buffer.io.write <> adapter.io.write
  buffer.io.orderedOut.ready := false.B
  io.index <> splitter.io.index
  io.unpredictable <> splitter.io.unpredictable

  val activeReg           = RegInit(false.B)
  val resultValidReg      = RegInit(false.B)
  val schedulerCfgPending = RegInit(false.B)
  val bufferCfgPending    = RegInit(false.B)
  val quantizerCfgPending = RegInit(false.B)
  val configReg           = Reg(new Sz3TraversalCodecConfig(maxSamples))
  val inputItemsReg       = RegInit(0.U(64.W))
  val indexItemsReg       = RegInit(0.U(64.W))
  val rawItemsReg         = RegInit(0.U(64.W))
  val finalQuantSeenReg   = RegInit(false.B)
  val finalNeedsRawReg    = RegInit(false.B)
  val finalRawDoneReg     = RegInit(false.B)
  val finalIndexDoneReg   = RegInit(false.B)
  val finalFeedbackDoneReg = RegInit(false.B)
  val resultReg           = Reg(new FrameResult(2))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !schedulerCfgPending && !bufferCfgPending && !quantizerCfgPending

  scheduler.io.cfg.valid := schedulerCfgPending
  scheduler.io.cfg.bits.frameId := configReg.frameId
  scheduler.io.cfg.bits.sampleCount := configReg.sampleCount
  when(scheduler.io.cfg.fire) {
    schedulerCfgPending := false.B
  }

  buffer.io.cfg.valid := bufferCfgPending
  buffer.io.cfg.bits.frameId := configReg.frameId
  buffer.io.cfg.bits.sampleCount := configReg.sampleCount
  buffer.io.cfg.bits.preloadSource := true.B
  when(buffer.io.cfg.fire) {
    bufferCfgPending := false.B
  }

  arithmetic.io.cfg.valid := quantizerCfgPending
  arithmetic.io.cfg.bits.frameId := configReg.frameId
  arithmetic.io.cfg.bits.absErrorBound := configReg.absErrorBound
  when(arithmetic.io.cfg.fire) {
    quantizerCfgPending := false.B
  }

  val configured =
    !schedulerCfgPending && !bufferCfgPending && !quantizerCfgPending
  buffer.io.load.valid := activeReg && configured && io.in.valid
  buffer.io.load.bits  := io.in.bits
  io.in.ready := activeReg && configured && buffer.io.load.ready

  io.result.valid := resultValidReg
  io.result.bits  := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val boundSupported = if (useBinary32Arithmetic) {
      !io.cfg.bits.absErrorBound(31) &&
        io.cfg.bits.absErrorBound(30, 23) =/= "hff".U &&
        io.cfg.bits.absErrorBound(30, 0).orR
    } else {
      io.cfg.bits.absErrorBound =/= 0.U
    }
    val supported =
      io.cfg.bits.sampleCount >= 1.U &&
      io.cfg.bits.sampleCount <= maxSamples.U &&
      boundSupported

    configReg            := io.cfg.bits
    inputItemsReg        := 0.U
    indexItemsReg        := 0.U
    rawItemsReg          := 0.U
    finalQuantSeenReg    := false.B
    finalNeedsRawReg     := false.B
    finalRawDoneReg      := false.B
    finalIndexDoneReg    := false.B
    finalFeedbackDoneReg := false.B

    when(supported) {
      activeReg           := true.B
      schedulerCfgPending := true.B
      bufferCfgPending    := true.B
      quantizerCfgPending := true.B
    }.otherwise {
      activeReg           := false.B
      schedulerCfgPending := false.B
      bufferCfgPending    := false.B
      quantizerCfgPending := false.B
      resultReg.frameId       := io.cfg.bits.frameId
      resultReg.status        := StreamStatus.UnsupportedConfig
      resultReg.sourceId      := moduleId.U
      resultReg.inputItems    := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputItems(1) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.outputBytes(1) := 0.U
      resultReg.blockCount     := 0.U
      resultValidReg := true.B
    }
  }

  val inputFire = io.in.fire
  val indexFire = io.index.fire
  val rawFire   = io.unpredictable.fire
  val nextInputItems = inputItemsReg + inputFire.asUInt
  val nextIndexItems = indexItemsReg + indexFire.asUInt
  val nextRawItems   = rawItemsReg + rawFire.asUInt

  when(inputFire) {
    inputItemsReg := nextInputItems
  }
  when(indexFire) {
    indexItemsReg := nextIndexItems
  }
  when(rawFire) {
    rawItemsReg := nextRawItems
  }

  val finalQuantEvent =
    splitter.io.in.fire && splitter.io.in.bits.frameEnd
  val finalIndexEvent = indexFire && io.index.bits.frameEnd
  val finalFeedbackEvent =
    adapter.io.write.fire && adapter.io.write.bits.frameEnd
  val finalRawEvent =
    rawFire && finalQuantSeenReg && finalNeedsRawReg

  when(finalQuantEvent) {
    finalQuantSeenReg := true.B
    finalNeedsRawReg := splitter.io.in.bits.quantIndex === 0.U
    when(splitter.io.in.bits.quantIndex =/= 0.U) {
      finalRawDoneReg := true.B
    }
  }
  when(finalIndexEvent) {
    finalIndexDoneReg := true.B
  }
  when(finalFeedbackEvent) {
    finalFeedbackDoneReg := true.B
  }
  when(finalRawEvent) {
    finalRawDoneReg := true.B
  }

  val finalQuantSeenNext = finalQuantSeenReg || finalQuantEvent
  val finalIndexDoneNext = finalIndexDoneReg || finalIndexEvent
  val finalFeedbackDoneNext = finalFeedbackDoneReg || finalFeedbackEvent
  val finalRawDoneNext =
    finalRawDoneReg ||
    (finalQuantEvent && splitter.io.in.bits.quantIndex =/= 0.U) ||
    finalRawEvent

  when(activeReg && finalQuantSeenNext && finalIndexDoneNext &&
      finalFeedbackDoneNext && finalRawDoneNext) {
    assert(nextInputItems === configReg.sampleCount)
    assert(nextIndexItems === configReg.sampleCount)
    activeReg := false.B
    resultReg.frameId        := configReg.frameId
    resultReg.status         := StreamStatus.Success
    resultReg.sourceId       := moduleId.U
    resultReg.inputItems     := nextInputItems
    resultReg.outputItems(0) := nextIndexItems
    resultReg.outputItems(1) := nextRawItems
    resultReg.outputBytes(0) := nextIndexItems << 1
    resultReg.outputBytes(1) := nextRawItems << 2
    resultReg.blockCount     := 0.U
    resultValidReg := true.B
  }

  val childError =
    scheduler.io.error.valid ||
    buffer.io.error.valid ||
    adapter.io.error.valid ||
    arithmetic.io.error.valid ||
    splitter.io.error.valid
  val childStatus = MuxCase(StreamStatus.InternalError, Seq(
    scheduler.io.error.valid -> scheduler.io.error.bits,
    buffer.io.error.valid    -> buffer.io.error.bits,
    adapter.io.error.valid   -> adapter.io.error.bits,
    arithmetic.io.error.valid -> arithmetic.io.error.bits,
    splitter.io.error.valid  -> splitter.io.error.bits
  ))

  when(activeReg && childError) {
    pipelineResetReg := true.B
    activeReg := false.B
    schedulerCfgPending := false.B
    bufferCfgPending    := false.B
    quantizerCfgPending := false.B
    resultReg.frameId        := configReg.frameId
    resultReg.status         := childStatus
    resultReg.sourceId       := moduleId.U
    resultReg.inputItems     := inputItemsReg
    resultReg.outputItems(0) := indexItemsReg
    resultReg.outputItems(1) := rawItemsReg
    resultReg.outputBytes(0) := indexItemsReg << 1
    resultReg.outputBytes(1) := rawItemsReg << 2
    resultReg.blockCount     := 0.U
    resultValidReg := true.B
  }
}

/** Emits the first complete bounded SZ3 forward traversal graph. */
object EmitSz3TraversalCompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalCompressor(64),
    Array("--target-dir", "build/sz3_traversal_compressor")
  )
}

/** Emits the traversal with the exact iterative-divider quantizer candidate. */
object EmitSz3TraversalCompressorIterativeQuantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalCompressor(64, useIterativeQuantizer = true),
    Array(
      "--target-dir", "build/sz3_traversal_compressor_iterative_quantizer"
    )
  )
}

/** Emits traversal with registered visit and iterative-quantizer timing cuts. */
object EmitSz3TraversalCompressorRegisteredVisit extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalCompressor(
      64,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true
    ),
    Array(
      "--target-dir", "build/sz3_traversal_compressor_registered_visit"
    )
  )
}

/** Emits the timing traversal with synchronous reconstructed-value storage. */
object EmitSz3TraversalCompressorSyncReconstructedBuffer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3TraversalCompressor(
      64,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useSynchronousReconstructedBuffer = true
    ),
    Array(
      "--target-dir",
      "build/sz3_traversal_compressor_sync_reconstructed_buffer"
    )
  )
}
