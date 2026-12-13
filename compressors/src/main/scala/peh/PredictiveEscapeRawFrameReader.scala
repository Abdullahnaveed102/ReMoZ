/*
 * ReMoZ | peh | PredictiveEscapeRawFrameReader
 *
 * - Input: in (DenseSideStoredFrame).
 * - Outputs: config (PredictiveEscapeConfig), out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameReader

/**
  * Validates and replays the dense-only record used by PEH1 raw fallback.
  *
  * Configuration is released before samples. The adapter rejects any side
  * item or `needsSide` marker, while the reusable reader checks counts,
  * inactive padding, and ordered frame replay under arbitrary backpressure.
  */
class PredictiveEscapeRawFrameReader(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)

  private val metadataBits = PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val maxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new DenseSideStoredFrame(
      sampleBits,
      sideBits = 1,
      maxFrameSamples,
      maxSideItems = 1,
      frameIdBits = 16,
      metadataBits = metadataBits
    )))
    val config = Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  private val reader = Module(new DenseSideFrameReader(
    sampleBits, 1, maxFrameSamples, 1, 16, metadataBits))

  val incomingErrorBound = io.in.bits.metadata(31, 0)
  val incomingRestartInterval = io.in.bits.metadata(metadataBits - 1, 32)
  val configMalformed = io.in.bits.denseCount === 0.U ||
    io.in.bits.denseCount > maxFrameSamples.U ||
    incomingErrorBound === 0.U ||
    incomingErrorBound > maxError.U(32.W) ||
    incomingRestartInterval === 0.U ||
    incomingRestartInterval > io.in.bits.denseCount
  val sidePresent = io.in.bits.sideCount =/= 0.U ||
    io.in.bits.denseNeedsSide.asUInt.orR
  val semanticMismatch = configMalformed || sidePresent

  reader.io.in.valid := io.in.valid && !semanticMismatch
  reader.io.in.bits := io.in.bits
  io.in.ready := Mux(
    io.in.valid && semanticMismatch, true.B, reader.io.in.ready)
  val semanticError = io.in.fire && semanticMismatch

  io.config.valid := reader.io.metadata.valid
  io.config.bits.frameId := reader.io.metadata.bits.frameId
  io.config.bits.sampleCount := reader.io.metadata.bits.denseCount
  io.config.bits.errorBound := reader.io.metadata.bits.metadata(31, 0)
  io.config.bits.restartInterval :=
    reader.io.metadata.bits.metadata(metadataBits - 1, 32)
  reader.io.metadata.ready := io.config.ready

  io.out.valid := reader.io.dense.valid
  io.out.bits.samples(0) := reader.io.dense.bits.data
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := reader.io.dense.bits.frameStart
  io.out.bits.frameEnd := reader.io.dense.bits.frameEnd
  reader.io.dense.ready := io.out.ready
  reader.io.side.ready := true.B

  io.error.valid := semanticError || reader.io.error.valid
  io.error.bits := Mux(
    semanticError,
    Mux(configMalformed,
      StreamStatus.UnsupportedConfig,
      StreamStatus.MalformedStream),
    reader.io.error.bits)
}

/** Emits the initial UInt16 PEH1 raw-frame replay adapter. */
object EmitPredictiveEscapeRawFrameReaderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeRawFrameReader(16, signedData = false, 64),
    Array("--target-dir", "build/predictive_escape_raw_frame_reader_u16")
  )
}
