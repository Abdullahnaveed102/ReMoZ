/*
 * ReMoZ | sz3 | Sz3Binary32StagedCodec
 *
 * Typed numeric IEEE-binary32 boundary around the shared SZ3 staged encoder.
 * - Definitions: Sz3Binary32SampleToStagedCompressor,
 *   Sz3Binary32StagedToSampleDecompressor, EmitSz3Binary32SampleToStagedCompressor64.
 */

package modularhwcomp.pipelines.sz3
import modularhwcomp.families.sz3.Sz3DisplacementSchedule

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Typed numeric IEEE-binary32 boundary around the shared SZ3 staged encoder.
  *
  * The wrapper changes no byte layout: it selects binary32 prediction and
  * quantization inside the shared traversal and then reuses the integer
  * profile's dense/side store, sparse Huffman entropy path, tree serializer,
  * raw-word serializer, staged header, framing, recovery, and accounting.
  * `errorBoundBits` is a positive finite binary32 value and is widened exactly
  * into the binary64 field already defined by the staged SZ3 descriptor.
  */
class Sz3Binary32SampleToStagedCompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxStagedBytes: Int = 8192,
    val moduleId: Int = 482,
    val expediteExactPredictionScale: Boolean = false,
    val portableNativeDecode: Boolean = false
) extends Module {
  def this(n: Int, entries: Int, bits: Int, bytes: Int, id: Int) = this(n, entries, bits, bytes, id, false, false)
  def this(n: Int, entries: Int, bits: Int, bytes: Int, id: Int, fast:Boolean) = this(n,entries,bits,bytes,id,fast,false)
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Sz3Binary32SampleToStagedConfig(maxSamples)))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val info = Decoupled(
      new Sz3StagedFrameInfo(maxSamples, maxStagedBytes))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
  })

  private val implementation = Module(new Sz3SampleToStagedCompressor(
    maxSamples = maxSamples,
    maxCodeEntries = maxCodeEntries,
    maxCodeBits = maxCodeBits,
    maxStagedBytes = maxStagedBytes,
    moduleId = moduleId,
    useIterativeHuffmanBuilder = true,
    usePipelinedSparseHistogram = true,
    useParentTableCodebookConverter = true,
    useEagerCaptureDenseSideReader = true,
    useIterativeQuantizer = true,
    useRegisteredVisitHandoff = true,
    useTrustedCodebookHandoff = true,
    useRegisteredDenseSidePrevalidation = true,
    useSynchronousDenseSideStorage = true,
    useExplicitBlockRamDenseSideStorage = true,
    useRegisteredDenseIndexHandoff = true,
    useTrustedTreeSerialization = true,
    useEarlySuccessResultPreparation = true,
    useRegisteredEntropyReplayHandoff = true,
    useRegisteredStorageMetadataHandoff = true,
    useRegisteredEntropyTreeHandoff = true,
    useRegisteredStagedOutputHandoff = true,
    useSynchronousReconstructedBuffer = true,
    useExplicitBlockRamReconstructedBuffer = true,
    useExplicitBlockRamEntropyByteStorage = true,
    useExplicitBlockRamEntropySymbolStorage = true,
    useRegisteredChildErrorHandoff = true,
    useBinary32Arithmetic = true
  ) {
    override def desiredName: String = "Sz3SampleToStagedCompressor"
    override protected def expediteBinary32Prediction: Boolean =
      Sz3Binary32SampleToStagedCompressor.this.expediteExactPredictionScale
    override protected def requirePortableNativeDecode: Boolean =
      Sz3Binary32SampleToStagedCompressor.this.portableNativeDecode
  })

  implementation.io.cfg.valid := io.cfg.valid
  io.cfg.ready := implementation.io.cfg.ready
  implementation.io.cfg.bits.frameId := io.cfg.bits.frameId
  implementation.io.cfg.bits.sampleCount := io.cfg.bits.sampleCount
  implementation.io.cfg.bits.absErrorBound := io.cfg.bits.errorBoundBits
  implementation.io.in <> io.in
  io.info <> implementation.io.info
  io.out <> implementation.io.out
  io.result <> implementation.io.result
}

/**
  * Typed numeric IEEE-binary32 boundary around the shared SZ3 staged decoder.
  *
  * The shared parser validates the complete descriptor, Huffman tree, entropy
  * payload, and raw-side count before traversal. The descriptor's binary64
  * error bound must narrow exactly to binary32; decoded nonzero indices use the
  * binary32 inverse arithmetic, while index-zero escapes preserve every raw
  * IEEE stored bit including signed zero, subnormal, infinity, and NaN words.
  */
class Sz3Binary32StagedToSampleDecompressor(
    val maxSamples: Int = 64,
    val maxCodeEntries: Int = 16,
    val maxCodeBits: Int = 16,
    val maxStagedBytes: Int = 8192,
    val moduleId: Int = 483,
    val useRegisteredDecodedDescriptorHandoff: Boolean = false,
    val expediteExactPredictionScale: Boolean = false,
    val displacementSchedule: Sz3DisplacementSchedule = Sz3DisplacementSchedule.Serial
) extends Module {
  def this(n:Int,e:Int,b:Int,m:Int,id:Int,reg:Boolean,fast:Boolean) =
    this(n,e,b,m,id,reg,fast,Sz3DisplacementSchedule.Serial)
  def this(n: Int, entries: Int, bits: Int, bytes: Int, id: Int, reg: Boolean) =
    this(n, entries, bits, bytes, id, reg, false)
  private val maxEntropyBytes =
    (maxSamples * maxCodeBits + 7) / 8

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Sz3StagedPayloadReadConfig(maxStagedBytes)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val info = Decoupled(
      new Sz3Binary32DecodedStagedFrameInfo(maxSamples))
    val out = Decoupled(new SampleBeat(1, 32))
    val result = Decoupled(new FrameResult(1))
  })

  private val implementation = Module(new Sz3StagedToSampleDecompressor(
    maxSamples = maxSamples,
    maxCodeEntries = maxCodeEntries,
    maxCodeBits = maxCodeBits,
    maxEntropyBytes = maxEntropyBytes,
    maxStagedBytes = maxStagedBytes,
    moduleId = moduleId,
    useSynchronousReconstructedBuffer = true,
    usePipelinedReconstructor = true,
    useRegisteredVisitHandoff = true,
    useExplicitBlockRamReconstructedBuffer = true,
    useSharedInverseValueStore = true,
    usePrefetchedSharedInverseValueStore = true,
    useDualBankSharedInverseValueStore = true,
    useRegisteredTreeByteHandoff = true,
    useSynchronousStagedPayloadStorage = true,
    useDirectTreeDecoder = true,
    useStreamingTreeParser = true,
    useRegisteredCollectionDecode = true,
    usePipelinedCollectionDecode = true,
    useSynchronousUnpredictableQueue = true,
    useExplicitBlockRamUnpredictableQueue = true,
    useBinary32Arithmetic = true,
    useRegisteredDescriptorHandoff = true,
    useRegisteredDecodedDescriptorHandoff = useRegisteredDecodedDescriptorHandoff
  ) {
    override def desiredName: String = "Sz3StagedToSampleDecompressor"
    override protected def expediteBinary32Prediction: Boolean =
      Sz3Binary32StagedToSampleDecompressor.this.expediteExactPredictionScale
    override protected def binary32DisplacementSchedule: Sz3DisplacementSchedule =
      Sz3Binary32StagedToSampleDecompressor.this.displacementSchedule
  })

  implementation.io.cfg <> io.cfg
  implementation.io.in <> io.in
  io.info.valid := implementation.io.info.valid
  implementation.io.info.ready := io.info.ready
  io.info.bits.frameId := implementation.io.info.bits.frameId
  io.info.bits.sampleCount := implementation.io.info.bits.sampleCount
  io.info.bits.errorBoundBits :=
    implementation.io.info.bits.absErrorBound
  io.out <> implementation.io.out
  io.result <> implementation.io.result
}

object EmitSz3Binary32SampleToStagedCompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32SampleToStagedCompressor(64),
    Array("--target-dir", "build/sz3_binary32_sample_to_staged_64")
  )
}

object EmitSz3Binary32StagedToSampleDecompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32StagedToSampleDecompressor(64),
    Array("--target-dir", "build/sz3_binary32_staged_to_sample_64")
  )
}

/**
  * Emits the unchanged selected numeric binary32 recipe at production depth.
  *
  * The 32 KiB staged envelope covers the exact 24,887-byte worst case for the
  * selected 16-symbol/16-bit entropy contract. This emitter establishes only
  * an elaboration and physical-characterization target; throughput and
  * workload-dependent format usefulness require separate complete-frame tests.
  */
object EmitSz3Binary32SampleToStagedCompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32SampleToStagedCompressor(
      maxSamples = 4096,
      maxCodeEntries = 16,
      maxCodeBits = 16,
      maxStagedBytes = 32768
    ),
    Array("--target-dir", "build/sz3_binary32_sample_to_staged_4096")
  )
}

/** Emits the reciprocal selected binary32 staged inverse at production depth. */
object EmitSz3Binary32StagedToSampleDecompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32StagedToSampleDecompressor(
      maxSamples = 4096,
      maxCodeEntries = 16,
      maxCodeBits = 16,
      maxStagedBytes = 32768,
      useRegisteredDecodedDescriptorHandoff = true
    ),
    Array("--target-dir", "build/sz3_binary32_staged_to_sample_4096")
  )
}
