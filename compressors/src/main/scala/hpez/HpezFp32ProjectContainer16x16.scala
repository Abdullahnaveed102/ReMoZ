/*
 * ReMoZ | hpez | HpezFp32ProjectContainer16x16
 *
 * Complete self-contained HPEZ Q2 project stream below Zstd.
 * - Definitions: HpezFp32ProjectContainerBuilder16x16,
 *   HpezFp32ProjectContainerDecoder16x16, HpezFp32ProjectContainerRoundTrip16x16.
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.formats.CountedByteSectionConcatenator
import modularhwcomp.formats.hpez.{
  HpezFp32ProjectContainerReader16x16,
  HpezFp32ProjectHeader16x16,
  HpezFp32ProjectHeader16x16Constants,
  HpezFp32ProjectHeaderSerializer16x16
}
import modularhwcomp.protocol.{ByteBeat, SampleBeat, StreamStatus}

/**
  * Complete self-contained HPEZ Q2 project stream below Zstd.
  *
  * The existing algorithm-matched entropy-payload builder produces the exact
  * tree, Huffman payload, raw-escape bytes, and reconstruction metadata. This
  * boundary serializes that metadata into the fixed project header and uses the
  * generic counted-section concatenator to produce one independently decodable
  * pre-Zstd frame. It does not claim byte compatibility with upstream QoZ.
  */
class HpezFp32ProjectContainerBuilder16x16 extends Module {
  import HpezFp32ProjectHeader16x16Constants._

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(new HpezFp32FrontEndConfig16x16))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val payload = withReset(childReset) {
    Module(new HpezFp32EntropyPayloadStreamBuilder16x16)
  }
  private val header = withReset(childReset) {
    Module(new HpezFp32ProjectHeaderSerializer16x16)
  }
  private val sections = withReset(childReset) {
    Module(new CountedByteSectionConcatenator(2, MaximumPayloadBytes))
  }

  payload.io.config <> io.config
  payload.io.in <> io.in

  private val descriptorReady = header.io.in.ready && sections.io.cfg.ready
  payload.io.descriptor.ready := descriptorReady
  header.io.in.valid :=
    payload.io.descriptor.valid && sections.io.cfg.ready
  sections.io.cfg.valid :=
    payload.io.descriptor.valid && header.io.in.ready

  private val headerFields = Wire(new HpezFp32ProjectHeader16x16)
  headerFields.frameId := payload.io.descriptor.bits.frameId
  headerFields.sampleCount := payload.io.descriptor.bits.sampleCount
  headerFields.huffmanEntryCount :=
    payload.io.descriptor.bits.huffmanEntryCount
  headerFields.huffmanNodeCount :=
    payload.io.descriptor.bits.huffmanNodeCount
  headerFields.treeByteCount := payload.io.descriptor.bits.treeByteCount
  headerFields.entropyBitCount := payload.io.descriptor.bits.entropyBitCount
  headerFields.entropyByteCount := payload.io.descriptor.bits.entropyByteCount
  headerFields.unpredictableCount :=
    payload.io.descriptor.bits.unpredictableCount
  headerFields.unpredictableByteCount :=
    payload.io.descriptor.bits.unpredictableByteCount
  headerFields.payloadByteCount :=
    payload.io.descriptor.bits.treeByteCount +&
      payload.io.descriptor.bits.entropyByteCount +&
      payload.io.descriptor.bits.unpredictableByteCount
  headerFields.levelErrorBoundBits :=
    payload.io.descriptor.bits.levelErrorBoundBits
  headerFields.isValid := true.B
  header.io.in.bits := headerFields

  sections.io.cfg.bits.frameId := payload.io.descriptor.bits.frameId
  sections.io.cfg.bits.sectionByteCounts(0) := HeaderBytes.U
  sections.io.cfg.bits.sectionByteCounts(1) := headerFields.payloadByteCount
  sections.io.in(0) <> header.io.out
  sections.io.in(1) <> payload.io.out
  io.out <> sections.io.out

  private val childErrors =
    Seq(payload.io.error, header.io.error, sections.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  io.error.valid := childError
  io.error.bits := MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  abortChildrenReg := childError
  io.busy :=
    payload.io.busy || sections.io.busy || abortChildrenReg
}

/**
  * Reciprocal self-contained HPEZ project stream decoder.
  *
  * The format reader validates and strips the fixed header before publishing a
  * configuration. The existing payload inverse then splits the three counted
  * sections, buffers entropy indices and raw escapes independently, and runs
  * the exact Q2 reconstruction order.
  */
class HpezFp32ProjectContainerDecoder16x16 extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val reader = withReset(childReset) {
    Module(new HpezFp32ProjectContainerReader16x16)
  }
  private val payload = withReset(childReset) {
    Module(new HpezFp32EntropyPayloadStreamDecoder16x16)
  }

  reader.io.in <> io.in
  payload.io.config.valid := reader.io.header.valid
  payload.io.config.bits.frameId := reader.io.header.bits.frameId
  payload.io.config.bits.leafCount :=
    reader.io.header.bits.huffmanEntryCount
  payload.io.config.bits.treeByteCount :=
    reader.io.header.bits.treeByteCount
  payload.io.config.bits.entropyBitCount :=
    reader.io.header.bits.entropyBitCount
  payload.io.config.bits.entropyByteCount :=
    reader.io.header.bits.entropyByteCount
  payload.io.config.bits.levelErrorBoundBits :=
    reader.io.header.bits.levelErrorBoundBits
  payload.io.config.bits.unpredictableCount :=
    reader.io.header.bits.unpredictableCount
  reader.io.header.ready := payload.io.config.ready
  payload.io.in <> reader.io.payload
  io.out <> payload.io.out

  private val childErrors = Seq(reader.io.error, payload.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  io.error.valid := childError
  io.error.bits := MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  abortChildrenReg := childError
  io.busy := reader.io.busy || payload.io.busy || abortChildrenReg
}

/** Connected verification top for the independently decodable pre-Zstd frame. */
class HpezFp32ProjectContainerRoundTrip16x16 extends Module {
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
    Module(new HpezFp32ProjectContainerBuilder16x16)
  }
  private val inverse = withReset(childReset) {
    Module(new HpezFp32ProjectContainerDecoder16x16)
  }

  forward.io.config <> io.config
  forward.io.in <> io.in
  inverse.io.in <> forward.io.out
  io.out <> inverse.io.out

  private val childError = forward.io.error.valid || inverse.io.error.valid
  io.error.valid := childError
  io.error.bits := Mux(
    inverse.io.error.valid, inverse.io.error.bits, forward.io.error.bits)
  abortChildrenReg := childError
  io.busy := forward.io.busy || inverse.io.busy || abortChildrenReg
}

object EmitHpezFp32ProjectContainerBuilder16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32ProjectContainerBuilder16x16,
    Array("--target-dir", "build/hpez_fp32_project_container_builder16x16"))
}

object EmitHpezFp32ProjectContainerDecoder16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32ProjectContainerDecoder16x16,
    Array("--target-dir", "build/hpez_fp32_project_container_decoder16x16"))
}
