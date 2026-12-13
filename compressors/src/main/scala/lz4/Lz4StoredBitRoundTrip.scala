/*
 * ReMoZ | lz4 | Lz4StoredBitRoundTrip
 *
 * - Inputs: cfg (FrameCommand), in (SampleBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  ScalarFormatLittleEndian,
  ScalarFormatLittleEndianParser,
  ScalarFormatLittleEndianSerializer
}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.infrastructure.{ElasticBuffer, FramedSampleGuard,
  FramedSampleGuardCommand, StoredBitCodecRoundTripController}
import modularhwcomp.protocol._

/**
  * Scalar-domain lifecycle controller for the exact stored-bit LZ4 path.
  *
  * The public command counts scalar values. The two LZ4 children operate on
  * bytes, so this controller performs the only count-domain conversion and
  * independently delivers one command to each child. A successful composite
  * result is not released until the compressor, inverse, and final scalar sink
  * have all completed; in particular, inverse completion alone is too early
  * when the scalar parser is stalled.
  *
  * `scalarFormat` is an elaboration-time semantic type. The LZ4 payload remains
  * byte-exact and never performs floating-point or fixed-point arithmetic.
  */
class Lz4StoredBitRoundTripController(
    override val scalarFormat: ScalarFormat,
    override val maxFrameBytes: Int = 64,
    override val moduleId: Int = 522
) extends StoredBitCodecRoundTripController(
      scalarFormat = scalarFormat,
      maxFrameBytes = maxFrameBytes,
      minimumEncodedBytes = 25,
      expectedInverseBlockCount = 1,
      moduleId = moduleId
    )

/**
  * Public exact scalar -> LZ4 -> scalar composition.
  *
  * The external stream is typed in scalar units. Internally the serializer and
  * parser preserve raw stored bits, while the bounded LZ4 pair operates on its
  * exact `L4I1` byte container. `useProductionStorage` selects the characterized
  * 4,096-byte block-RAM recipe; it does not change stream semantics.
  */
class Lz4StoredBitRoundTrip(
    val scalarFormat: ScalarFormat,
    val maxFrameBytes: Int = 64,
    val tokenLiteralBytes: Int = 8,
    val tableEntries: Int = 16,
    val codecBytes: Int = 4,
    val moduleId: Int = 522,
    val useProductionStorage: Boolean = false,
    val insertCodecBridgeBuffer: Boolean = false
) extends Module {
  private val storageBits =
    ScalarFormatLittleEndian.requireSupported(scalarFormat)

  require(maxFrameBytes >= 4 && isPow2(maxFrameBytes))
  require(maxFrameBytes % (storageBits / 8) == 0)
  require(tokenLiteralBytes >= 1 && tokenLiteralBytes <= maxFrameBytes)
  require(tableEntries >= 2 && isPow2(tableEntries))
  require(codecBytes >= 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, storageBits)))
    val out = Decoupled(new SampleBeat(1, storageBits))
    val result = Decoupled(new FrameResult(1))
  })

  val controller = Module(new Lz4StoredBitRoundTripController(
    scalarFormat, maxFrameBytes, moduleId))
  val childReset = reset.asBool || controller.io.abort

  val serializer = withReset(childReset) {
    Module(new ScalarFormatLittleEndianSerializer(scalarFormat))
  }
  val compressor = withReset(childReset) {
    Module(new Lz4SimpleIntCompressor(
      maxFrameBytes = maxFrameBytes,
      tokenLiteralBytes = tokenLiteralBytes,
      tableEntries = tableEntries,
      outBytes = codecBytes,
      useBlockRamCandidateTable = useProductionStorage,
      useBlockRamCandidateMetadata = useProductionStorage,
      useRegisteredCompareBoundary = useProductionStorage,
      useBlockRamSourceStorage = useProductionStorage,
      useBlockRamContainerStorage = useProductionStorage,
      useDirectTokenBlockSerializer = true,
      useBlockRamFormatStorage = useProductionStorage,
      useRegisteredCandidateHashAddress = true,
      useCandidateResponseCaptureOverlap = true,
      sourceFormat = Some(scalarFormat)
    ))
  }
  val decompressor = withReset(childReset) {
    Module(new Lz4SimpleIntDecompressor(
      maxFrameBytes = maxFrameBytes,
      tokenLiteralBytes = tokenLiteralBytes,
      inBytes = codecBytes,
      useBlockRamHistory = useProductionStorage,
      registerParserInput = true,
      stageSequenceValidation = false,
      useDirectTokenParser = true,
      useBlockRamContainerStorage = useProductionStorage,
      useBlockRamFormatStorage = useProductionStorage,
      sourceFormat = Some(scalarFormat)
    ))
  }
  val parser = withReset(childReset) {
    Module(new ScalarFormatLittleEndianParser(scalarFormat))
  }
  val ingressGuard = withReset(childReset) {
    Module(new FramedSampleGuard(scalarFormat, lanes = 1))
  }
  val egressGuard = withReset(childReset) {
    Module(new FramedSampleGuard(scalarFormat, lanes = 1))
  }

  controller.io.cfg <> io.cfg
  ingressGuard.io.cfg <> controller.io.ingressCfg
  egressGuard.io.cfg <> controller.io.egressCfg
  compressor.io.cfg <> controller.io.compressorCfg
  decompressor.io.cfg <> controller.io.decompressorCfg
  controller.io.compressorResult <> compressor.io.result
  controller.io.decompressorResult <> decompressor.io.result

  ingressGuard.io.in.valid := io.in.valid
  ingressGuard.io.in.bits := io.in.bits
  io.in.ready := ingressGuard.io.in.ready && controller.io.publicDataEnable
  serializer.io.in.valid := ingressGuard.io.out.valid &&
    controller.io.publicDataEnable
  serializer.io.in.bits := ingressGuard.io.out.bits
  ingressGuard.io.out.ready := serializer.io.in.ready && controller.io.publicDataEnable
  compressor.io.in <> serializer.io.out
  if (insertCodecBridgeBuffer) {
    val codecBridge = withReset(childReset) {
      Module(new ElasticBuffer(new ByteBeat(codecBytes), entries = 2,
        isolateReady = true))
    }
    codecBridge.io.in <> compressor.io.out
    decompressor.io.in <> codecBridge.io.out
  } else {
    decompressor.io.in <> compressor.io.out
  }
  parser.io.in <> decompressor.io.out
  egressGuard.io.in <> parser.io.out
  io.out.valid := egressGuard.io.out.valid &&
    controller.io.publicDataEnable
  io.out.bits := egressGuard.io.out.bits
  egressGuard.io.out.ready := io.out.ready && controller.io.publicDataEnable
  io.result <> controller.io.result

  ingressGuard.io.clear := controller.io.ingressClear
  egressGuard.io.clear := controller.io.egressClear

  controller.io.ingressError <> ingressGuard.io.error
  controller.io.sourceError <> serializer.io.error
  controller.io.parserError <> parser.io.error
  controller.io.sinkError <> egressGuard.io.error
  controller.io.sinkDone <> egressGuard.io.done
}

/** Production-capacity exact binary16 stored-bit round trip. */
object EmitLz4StoredBitRoundTripBinary16Production extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4StoredBitRoundTrip(
      scalarFormat = ScalarFormat.binary16,
      maxFrameBytes = 4096,
      tokenLiteralBytes = 8,
      tableEntries = 4096,
      codecBytes = 4,
      useProductionStorage = true),
    Array("--target-dir",
      "build/lz4_stored_bit_round_trip_binary16_production")
  )
}

/** Production-capacity exact binary32 stored-bit round trip. */
object EmitLz4StoredBitRoundTripBinary32Production extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4StoredBitRoundTrip(
      scalarFormat = ScalarFormat.binary32,
      maxFrameBytes = 4096,
      tokenLiteralBytes = 8,
      tableEntries = 4096,
      codecBytes = 4,
      useProductionStorage = true),
    Array("--target-dir",
      "build/lz4_stored_bit_round_trip_binary32_production")
  )
}
/**
  * Production-capacity exact bfloat16 stored-bit round trip.
  *
  * This profile preserves every stored bit and does not claim bfloat16
  * arithmetic or bounded-lossy floating-point compression.
  */
object EmitLz4StoredBitRoundTripBFloat16Production extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4StoredBitRoundTrip(
      scalarFormat = ScalarFormat.BFloat16,
      maxFrameBytes = 4096,
      tokenLiteralBytes = 8,
      tableEntries = 4096,
      codecBytes = 4,
      useProductionStorage = true),
    Array("--target-dir",
      "build/lz4_stored_bit_round_trip_bfloat16_production")
  )
}
