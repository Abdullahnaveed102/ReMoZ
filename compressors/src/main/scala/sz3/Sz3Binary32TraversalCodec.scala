/*
 * ReMoZ | sz3 | Sz3Binary32TraversalCodec
 *
 * Typed IEEE-binary32 boundary around the shared SZ3 forward traversal shell.
 * - Definitions: Sz3Binary32TraversalCompressor, Sz3Binary32TraversalDecompressor,
 *   EmitSz3Binary32TraversalCompressor64.
 */

package modularhwcomp.pipelines.sz3
import modularhwcomp.families.sz3.Sz3DisplacementSchedule

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Typed IEEE-binary32 boundary around the shared SZ3 forward traversal shell.
  *
  * Scheduler, reconstructed-value storage, visit reservation, dense/sparse
  * splitting, framing, and accounting are exactly the same modules as the
  * signed-int32 profile. Only the arithmetic boundary is selected as binary32.
  * This wrapper prevents the internal physical UInt32 configuration field from
  * obscuring the public meaning of `errorBoundBits`.
  */
class Sz3Binary32TraversalCompressor(
    val maxSamples: Int = 64,
    val moduleId: Int = 480,
    val useRegisteredVisitHandoff: Boolean = true,
    val useSynchronousReconstructedBuffer: Boolean = false,
    val useExplicitBlockRamReconstructedBuffer: Boolean = false,
    val useParallelReconstructedBufferReads: Boolean = false,
    val useDualPortReconstructedBufferReads: Boolean = false,
    val expediteExactPredictionScale: Boolean = false,
    val maxPredictableIndices: Int = 0,
    val portableNativeDecode: Boolean = false
) extends Module {
  def this(n: Int, id: Int, reg: Boolean, sync: Boolean, ram: Boolean, par: Boolean, dual: Boolean) =
    this(n, id, reg, sync, ram, par, dual, false, 0, false)
  def this(n:Int, id:Int, reg:Boolean, sync:Boolean, ram:Boolean, par:Boolean, dual:Boolean, fast:Boolean, indices:Int) =
    this(n,id,reg,sync,ram,par,dual,fast,indices,false)
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Sz3Binary32TraversalCodecConfig(maxSamples)))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val index = Decoupled(new Sz3QuantizationIndex)
    val unpredictable = Decoupled(new Sz3UnpredictableValue)
    val result = Decoupled(new FrameResult(2))
  })

  private val implementation = Module(new Sz3TraversalCompressor(
    maxSamples = maxSamples,
    moduleId = moduleId,
    useIterativeQuantizer = false,
    useRegisteredVisitHandoff = useRegisteredVisitHandoff,
    useSynchronousReconstructedBuffer = useSynchronousReconstructedBuffer,
    useExplicitBlockRamReconstructedBuffer =
      useExplicitBlockRamReconstructedBuffer,
    useParallelReconstructedBufferReads =
      useParallelReconstructedBufferReads,
    useDualPortReconstructedBufferReads = useDualPortReconstructedBufferReads,
    useBinary32Arithmetic = true,
    maxPredictableIndices = maxPredictableIndices,
    expediteExactPredictionScale = expediteExactPredictionScale,
    portableNativeDecode = portableNativeDecode
  ))

  implementation.io.cfg.valid := io.cfg.valid
  io.cfg.ready := implementation.io.cfg.ready
  implementation.io.cfg.bits.frameId := io.cfg.bits.frameId
  implementation.io.cfg.bits.sampleCount := io.cfg.bits.sampleCount
  implementation.io.cfg.bits.absErrorBound := io.cfg.bits.errorBoundBits
  implementation.io.in <> io.in
  io.index <> implementation.io.index
  io.unpredictable <> implementation.io.unpredictable
  io.result <> implementation.io.result
}

/**
  * Typed IEEE-binary32 boundary around the shared SZ3 inverse traversal shell.
  *
  * The dense index and sparse raw streams have the same exact physical form as
  * the integer profile. Their raw UInt32 words are interpreted as IEEE stored
  * patterns only at this typed boundary and within binary32 arithmetic stages.
  */
class Sz3Binary32TraversalDecompressor(
    val maxSamples: Int = 64,
    val moduleId: Int = 481,
    val useRegisteredVisitHandoff: Boolean = true,
    val useSynchronousReconstructedBuffer: Boolean = false,
    val useExplicitBlockRamReconstructedBuffer: Boolean = false,
    val useSharedInverseValueStore: Boolean = false,
    val usePrefetchedSharedInverseValueStore: Boolean = false,
    val useDualBankSharedInverseValueStore: Boolean = false,
    val expediteExactPredictionScale: Boolean = false,
    val displacementSchedule: Sz3DisplacementSchedule = Sz3DisplacementSchedule.Serial
) extends Module {
  def this(n:Int,id:Int,reg:Boolean,sync:Boolean,ram:Boolean,shared:Boolean,pref:Boolean,dual:Boolean,fast:Boolean) =
    this(n,id,reg,sync,ram,shared,pref,dual,fast,Sz3DisplacementSchedule.Serial)
  def this(n: Int, id: Int, reg: Boolean, sync: Boolean, ram: Boolean, shared: Boolean, pref: Boolean, dual: Boolean) =
    this(n, id, reg, sync, ram, shared, pref, dual, false)
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Sz3Binary32TraversalCodecConfig(maxSamples)))
    val index = Flipped(Decoupled(new Sz3QuantizationIndex))
    val unpredictable = Flipped(Decoupled(new Sz3UnpredictableValue))
    val out = Decoupled(new SampleBeat(1, 32))
    val result = Decoupled(new FrameResult(1))
  })

  private val implementation = Module(new Sz3TraversalDecompressor(
    maxSamples = maxSamples,
    moduleId = moduleId,
    useSynchronousReconstructedBuffer = useSynchronousReconstructedBuffer,
    usePipelinedReconstructor = false,
    useRegisteredVisitHandoff = useRegisteredVisitHandoff,
    useExplicitBlockRamReconstructedBuffer =
      useExplicitBlockRamReconstructedBuffer,
    useSharedInverseValueStore = useSharedInverseValueStore,
    usePrefetchedSharedInverseValueStore =
      usePrefetchedSharedInverseValueStore,
    useDualBankSharedInverseValueStore = useDualBankSharedInverseValueStore,
    useBinary32Arithmetic = true,
    expediteExactPredictionScale = expediteExactPredictionScale,
    displacementSchedule = displacementSchedule
  ))

  implementation.io.cfg.valid := io.cfg.valid
  io.cfg.ready := implementation.io.cfg.ready
  implementation.io.cfg.bits.frameId := io.cfg.bits.frameId
  implementation.io.cfg.bits.sampleCount := io.cfg.bits.sampleCount
  implementation.io.cfg.bits.absErrorBound := io.cfg.bits.errorBoundBits
  implementation.io.index <> io.index
  implementation.io.unpredictable <> io.unpredictable
  io.out <> implementation.io.out
  io.result <> implementation.io.result
}

object EmitSz3Binary32TraversalCompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32TraversalCompressor(64),
    Array("--target-dir", "build/sz3_binary32_traversal_compressor64")
  )
}

object EmitSz3Binary32TraversalDecompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32TraversalDecompressor(64),
    Array("--target-dir", "build/sz3_binary32_traversal_decompressor64")
  )
}
