/*
 * ReMoZ | snappy | SnappyStoredBitRoundTrip
 *
 * - Inputs: cfg (FrameCommand), in (SampleBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.snappy

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  ScalarFormatLittleEndian,
  ScalarFormatLittleEndianParser,
  ScalarFormatLittleEndianSerializer
}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.infrastructure.{
  ElasticBuffer,
  FramedSampleGuard,
  StoredBitCodecRoundTripController
}
import modularhwcomp.protocol._

/**
  * Snappy specialization of the reusable stored-bit byte-codec lifecycle.
  *
  * SNI1 uses the shared 24-byte container plus at least one raw payload byte,
  * so a successful encoded file is at least 25 bytes. The inverse reports the
  * parsed SNI1 record count, which must match the compressor's record count.
  * Neither rule depends on the source scalar meaning.
  */
class SnappyStoredBitRoundTripController(
    override val scalarFormat: ScalarFormat,
    override val maxFrameBytes: Int = 64,
    override val moduleId: Int = 532
) extends StoredBitCodecRoundTripController(
      scalarFormat = scalarFormat,
      maxFrameBytes = maxFrameBytes,
      minimumEncodedBytes = 25,
      expectedInverseBlockCount = 1,
      inverseBlockCountMatchesCompressor = true,
      moduleId = moduleId
    )

/**
  * Exact scalar -> Snappy SNI1 -> scalar composition.
  *
  * The public stream is typed in scalar units. The format-aware serializer and
  * parser preserve stored bits exactly; the existing Snappy compressor and
  * inverse remain a single byte-oriented implementation. Thus one elaboration
  * parameter supports UInt, SInt, fixed-point, IEEE, bfloat16, and opaque
  * representations at the audited 8/16/32-bit storage widths without copying
  * the compressor. No floating-point arithmetic is claimed.
  */
class SnappyStoredBitRoundTrip(
    val scalarFormat: ScalarFormat,
    val maxFrameBytes: Int = 64,
    val tokenLiteralBytes: Int = 8,
    val tableEntries: Int = 256,
    val codecBytes: Int = 4,
    val moduleId: Int = 532,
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

  val controller = Module(new SnappyStoredBitRoundTripController(
    scalarFormat, maxFrameBytes, moduleId))
  val childReset = reset.asBool || controller.io.abort

  val serializer = withReset(childReset) {
    Module(new ScalarFormatLittleEndianSerializer(scalarFormat))
  }
  val compressor = withReset(childReset) {
    Module(new SnappySimpleIntCompressor(
      maxFrameBytes = maxFrameBytes,
      tokenLiteralBytes = tokenLiteralBytes,
      tableEntries = tableEntries,
      outBytes = codecBytes,
      useBlockRamCandidateTable = useProductionStorage,
      useBlockRamCandidateMetadata = useProductionStorage,
      useRegisteredCompareBoundary = useProductionStorage,
      useBlockRamSourceStorage = useProductionStorage,
      useBlockRamContainerStorage = useProductionStorage,
      useRegisteredCandidateHashAddress = true,
      useCandidateResponseCaptureOverlap = true,
      sourceFormat = Some(scalarFormat)
    ))
  }
  val decompressor = withReset(childReset) {
    Module(new SnappySimpleIntDecompressor(
      maxFrameBytes = maxFrameBytes,
      tokenLiteralBytes = tokenLiteralBytes,
      inBytes = codecBytes,
      useBlockRamHistory = useProductionStorage,
      registerParserInput = true,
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
  ingressGuard.io.out.ready := serializer.io.in.ready &&
    controller.io.publicDataEnable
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
  egressGuard.io.out.ready := io.out.ready &&
    controller.io.publicDataEnable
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
object EmitSnappyStoredBitRoundTripBinary16Production extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyStoredBitRoundTrip(
      scalarFormat = ScalarFormat.binary16,
      maxFrameBytes = 4096,
      tokenLiteralBytes = 8,
      tableEntries = 4096,
      codecBytes = 4,
      useProductionStorage = true),
    Array("--target-dir",
      "build/snappy_stored_bit_round_trip_binary16_production")
  )
}

/** Production-capacity exact binary32 stored-bit round trip. */
object EmitSnappyStoredBitRoundTripBinary32Production extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyStoredBitRoundTrip(
      scalarFormat = ScalarFormat.binary32,
      maxFrameBytes = 4096,
      tokenLiteralBytes = 8,
      tableEntries = 4096,
      codecBytes = 4,
      useProductionStorage = true),
    Array("--target-dir",
      "build/snappy_stored_bit_round_trip_binary32_production")
  )
}
