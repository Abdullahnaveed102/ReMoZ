/*
 * ReMoZ | peh | PredictiveEscapeRawFrameWriter
 *
 * - Inputs: config (PredictiveEscapeConfig), in (SampleBeat).
 * - Outputs: out (DenseSideStoredFrame), error (StreamStatus).
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameWriter

/**
  * Retains the exact PEH1 source frame for a possible raw-mode fallback.
  *
  * Original samples are represented as a generic dense-only stored frame: the
  * sample is the dense value, `needsSide` is always false, and the one-lane
  * dummy side store remains empty. This adapter therefore adds no new storage
  * primitive and preserves the same frame metadata as the mapped candidate.
  */
class PredictiveEscapeRawFrameWriter(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)

  private val metadataBits = PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val countBits = log2Ceil(maxFrameSamples + 1)
  private val maxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits)))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new DenseSideStoredFrame(
      sampleBits,
      sideBits = 1,
      maxFrameSamples,
      maxSideItems = 1,
      frameIdBits = 16,
      metadataBits = metadataBits
    ))
    val error = Valid(StreamStatus())
  })

  val abortChildReg = RegInit(false.B)
  val activeReg = RegInit(false.B)
  val sampleCountReg = RegInit(0.U(countBits.W))
  val sampleIndexReg = RegInit(0.U(countBits.W))
  val childReset = reset.asBool || abortChildReg
  private val writer = withReset(childReset) {
    Module(new DenseSideFrameWriter(
      sampleBits, 1, maxFrameSamples, 1, 16, metadataBits))
  }

  val configMalformed = io.config.bits.sampleCount === 0.U ||
    io.config.bits.sampleCount > maxFrameSamples.U ||
    io.config.bits.errorBound === 0.U ||
    io.config.bits.errorBound > maxError.U(32.W) ||
    io.config.bits.restartInterval === 0.U ||
    io.config.bits.restartInterval > io.config.bits.sampleCount

  writer.io.cfg.valid := io.config.valid && !configMalformed &&
    !abortChildReg && !activeReg
  writer.io.cfg.bits.frameId := io.config.bits.frameId
  writer.io.cfg.bits.denseCount := io.config.bits.sampleCount
  writer.io.cfg.bits.metadata := Cat(
    io.config.bits.restartInterval, io.config.bits.errorBound)
  io.config.ready := !abortChildReg && !activeReg && writer.io.cfg.ready

  val expectedStart = sampleIndexReg === 0.U
  val expectedEnd = sampleIndexReg + 1.U === sampleCountReg
  val inputMalformed = activeReg && io.in.valid && (
    io.in.bits.nSamples =/= 1.U ||
    io.in.bits.frameStart =/= expectedStart ||
    io.in.bits.frameEnd =/= expectedEnd)

  writer.io.dense.valid := io.in.valid && activeReg &&
    !inputMalformed && !abortChildReg
  writer.io.dense.bits.data := io.in.bits.samples(0)
  writer.io.dense.bits.needsSide := false.B
  writer.io.dense.bits.frameStart := io.in.bits.frameStart
  writer.io.dense.bits.frameEnd := io.in.bits.frameEnd
  writer.io.side.valid := false.B
  writer.io.side.bits.data := 0.U
  io.in.ready := activeReg && !abortChildReg &&
    Mux(inputMalformed, true.B, writer.io.dense.ready)
  io.out <> writer.io.out

  val configError = io.config.fire && configMalformed
  val streamError = io.in.fire && inputMalformed
  val childError = writer.io.error.valid
  io.error.valid := configError || streamError || childError
  io.error.bits := Mux(
    configError,
    StreamStatus.UnsupportedConfig,
    Mux(streamError, StreamStatus.ProtocolViolation, writer.io.error.bits))

  abortChildReg := false.B
  when(io.config.fire && !configMalformed) {
    activeReg := true.B
    sampleCountReg := io.config.bits.sampleCount
    sampleIndexReg := 0.U
  }
  when(writer.io.dense.fire) {
    when(expectedEnd) {
      activeReg := false.B
    }.otherwise {
      sampleIndexReg := sampleIndexReg + 1.U
    }
  }
  when(streamError || childError) {
    abortChildReg := true.B
    activeReg := false.B
  }
}

/** Emits the initial UInt16 PEH1 raw-frame retention adapter. */
object EmitPredictiveEscapeRawFrameWriterUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeRawFrameWriter(16, signedData = false, 64),
    Array("--target-dir", "build/predictive_escape_raw_frame_writer_u16")
  )
}
