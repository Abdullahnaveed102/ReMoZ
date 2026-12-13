/*
 * ReMoZ | hpez | HpezFp32EntropyPayloadStream16x16
 *
 * Presents the three HPEZ project payload sections as one canonical byte frame.
 * - Definitions: HpezFp32EntropyPayloadStreamBuilder16x16,
 *   HpezFp32EntropyPayloadStreamDecoder16x16, HpezFp32EntropyPayloadStreamRoundTrip16x16.
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.formats.{
  CountedByteSectionConcatenator,
  CountedByteSectionSplitter
}
import modularhwcomp.protocol.{ByteBeat, SampleBeat, StreamStatus}

/**
  * Presents the three HPEZ project payload sections as one canonical byte frame.
  *
  * Exact section lengths remain in the separately accepted descriptor. The
  * generic counted-section controller validates each local byte frame, skips
  * empty raw-side sections, and restamps one global marker pair without
  * interpreting any byte. This is the direct pre-Zstd algorithm boundary.
  */
class HpezFp32EntropyPayloadStreamBuilder16x16 extends Module {
  val io = IO(new Bundle {
    val config = Flipped(Decoupled(new HpezFp32FrontEndConfig16x16))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val descriptor = Decoupled(new HpezFp32EntropyPayloadDescriptor16x16)
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val payload = withReset(childReset) {
    Module(new HpezFp32EntropyPayloadBuilder16x16)
  }
  private val sections = withReset(childReset) {
    Module(new CountedByteSectionConcatenator(3, 1024))
  }

  payload.io.config <> io.config
  payload.io.in <> io.in

  private val descriptorCanCommit =
    io.descriptor.ready && sections.io.cfg.ready
  payload.io.descriptor.ready := descriptorCanCommit
  io.descriptor.valid :=
    payload.io.descriptor.valid && sections.io.cfg.ready
  io.descriptor.bits := payload.io.descriptor.bits
  sections.io.cfg.valid :=
    payload.io.descriptor.valid && io.descriptor.ready
  sections.io.cfg.bits.frameId := payload.io.descriptor.bits.frameId
  sections.io.cfg.bits.sectionByteCounts(0) :=
    payload.io.descriptor.bits.treeByteCount
  sections.io.cfg.bits.sectionByteCounts(1) :=
    payload.io.descriptor.bits.entropyByteCount
  sections.io.cfg.bits.sectionByteCounts(2) :=
    payload.io.descriptor.bits.unpredictableByteCount

  sections.io.in(0) <> payload.io.treeBytes
  sections.io.in(1) <> payload.io.entropyBytes
  sections.io.in(2) <> payload.io.unpredictableBytes
  io.out <> sections.io.out

  private val childError = payload.io.error.valid || sections.io.error.valid
  io.error.valid := childError
  io.error.bits := Mux(
    sections.io.error.valid, sections.io.error.bits, payload.io.error.bits)
  abortChildrenReg := childError
  io.busy := payload.io.busy || sections.io.busy || abortChildrenReg
}

/** Reciprocal single-stream boundary using the same exact counted sections. */
class HpezFp32EntropyPayloadStreamDecoder16x16 extends Module {
  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new HpezFp32EntropyPayloadDecodeConfig16x16))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val sections = withReset(childReset) {
    Module(new CountedByteSectionSplitter(3, 1024))
  }
  private val payload = withReset(childReset) {
    Module(new HpezFp32EntropyPayloadByteDecoder16x16)
  }

  private val childrenReady =
    sections.io.cfg.ready && payload.io.config.ready
  sections.io.cfg.valid := io.config.valid && payload.io.config.ready
  sections.io.cfg.bits.frameId := io.config.bits.frameId
  sections.io.cfg.bits.sectionByteCounts(0) := io.config.bits.treeByteCount
  sections.io.cfg.bits.sectionByteCounts(1) := io.config.bits.entropyByteCount
  sections.io.cfg.bits.sectionByteCounts(2) :=
    io.config.bits.unpredictableCount << 2
  payload.io.config.valid := io.config.valid && sections.io.cfg.ready
  payload.io.config.bits := io.config.bits
  io.config.ready := childrenReady

  sections.io.in <> io.in
  payload.io.treeBytes <> sections.io.out(0)
  payload.io.entropyBytes <> sections.io.out(1)
  payload.io.unpredictableBytes <> sections.io.out(2)
  io.out <> payload.io.out

  private val childError = sections.io.error.valid || payload.io.error.valid
  io.error.valid := childError
  io.error.bits := Mux(
    payload.io.error.valid, payload.io.error.bits, sections.io.error.bits)
  abortChildrenReg := childError
  io.busy := sections.io.busy || payload.io.busy || abortChildrenReg
}

/**
  * Connected verification composition for the complete project pre-Zstd path.
  *
  * The exact forward descriptor configures the reciprocal path before the
  * first concatenated byte is allowed to leave. It is an integration proof,
  * not a deployed loopback architecture.
  */
class HpezFp32EntropyPayloadStreamRoundTrip16x16 extends Module {
  val io = IO(new Bundle {
    val config = Flipped(Decoupled(new HpezFp32FrontEndConfig16x16))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val forward = withReset(childReset) {
    Module(new HpezFp32EntropyPayloadStreamBuilder16x16)
  }
  private val inverse = withReset(childReset) {
    Module(new HpezFp32EntropyPayloadStreamDecoder16x16)
  }

  forward.io.config <> io.config
  forward.io.in <> io.in
  inverse.io.config.valid := forward.io.descriptor.valid
  inverse.io.config.bits.frameId := forward.io.descriptor.bits.frameId
  inverse.io.config.bits.leafCount :=
    forward.io.descriptor.bits.huffmanEntryCount
  inverse.io.config.bits.treeByteCount :=
    forward.io.descriptor.bits.treeByteCount
  inverse.io.config.bits.entropyBitCount :=
    forward.io.descriptor.bits.entropyBitCount
  inverse.io.config.bits.entropyByteCount :=
    forward.io.descriptor.bits.entropyByteCount
  inverse.io.config.bits.levelErrorBoundBits :=
    forward.io.descriptor.bits.levelErrorBoundBits
  inverse.io.config.bits.unpredictableCount :=
    forward.io.descriptor.bits.unpredictableCount
  forward.io.descriptor.ready := inverse.io.config.ready
  inverse.io.in <> forward.io.out
  io.out <> inverse.io.out

  private val childError = forward.io.error.valid || inverse.io.error.valid
  io.error.valid := childError
  io.error.bits := Mux(
    inverse.io.error.valid, inverse.io.error.bits, forward.io.error.bits)
  abortChildrenReg := childError
  io.busy := forward.io.busy || inverse.io.busy || abortChildrenReg
}

object EmitHpezFp32EntropyPayloadStreamBuilder16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32EntropyPayloadStreamBuilder16x16,
    Array(
      "--target-dir",
      "build/hpez_fp32_entropy_payload_stream_builder16x16"))
}

object EmitHpezFp32EntropyPayloadStreamDecoder16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32EntropyPayloadStreamDecoder16x16,
    Array(
      "--target-dir",
      "build/hpez_fp32_entropy_payload_stream_decoder16x16"))
}
