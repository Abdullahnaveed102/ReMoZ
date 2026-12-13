/*
 * ReMoZ | hpez | HpezFp32EntropyPayloadBuilder16x16
 *
 * - Inputs: config (HpezFp32FrontEndConfig16x16), in (SampleBeat).
 * - Outputs: descriptor, treeBytes, entropyBytes, unpredictableBytes, error, busy.
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.FixedInt32LittleEndianSerializer
import modularhwcomp.protocol._

/** Exact section sizes and reconstruction metadata for one HPEZ project payload. */
class HpezFp32EntropyPayloadDescriptor16x16 extends Bundle {
  val frameId = UInt(16.W)
  val sampleCount = UInt(9.W)
  val huffmanEntryCount = UInt(9.W)
  val huffmanNodeCount = UInt(9.W)
  val treeByteCount = UInt(10.W)
  val entropyBitCount = UInt(13.W)
  val entropyByteCount = UInt(10.W)
  val unpredictableCount = UInt(9.W)
  val unpredictableByteCount = UInt(11.W)
  val levelErrorBoundBits = Vec(4, UInt(64.W))
}

/**
  * Connected HPEZ Q2 FP32 forward path through all project payload sections.
  *
  * The reference-locked predictive front end and generic dense/side store first
  * retain 256 UInt16 quantization indices plus only the ordered raw FP32 escape
  * values. The HPEZ entropy parent then schedules the library's generic sparse
  * histogram, Huffman tree, codebook replay, compact tree serializer, and
  * MSB-first bit packer. In parallel with the second dense replay, the generic
  * fixed-word adapter emits each raw FP32 pattern as four little-endian bytes.
  *
  * The descriptor is published before any section byte and gives exact lengths
  * for an enclosing container. Tree, entropy, and unpredictable data remain
  * distinct typed byte sections; this module deliberately does not invent a
  * QoZ-compatible file header or claim upstream byte compatibility. Both
  * retained stores are released atomically only after every payload byte has
  * drained, preventing a new frame from overwriting live reconstruction data.
  */
class HpezFp32EntropyPayloadBuilder16x16 extends Module {
  private object State extends ChiselEnum {
    val Idle, AwaitSourceDescriptor, Analyze, PublishDescriptor,
        LaunchPayload, StreamPayload, Release = Value
  }
  import State._

  private val FrameSamples = 256
  private val SourceMetadataBits = 256

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(new HpezFp32FrontEndConfig16x16))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val descriptor = Decoupled(new HpezFp32EntropyPayloadDescriptor16x16)
    val treeBytes = Decoupled(new ByteBeat(1))
    val entropyBytes = Decoupled(new ByteBeat(1))
    val unpredictableBytes = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val source = withReset(childReset) {
    Module(new HpezFp32QuantizedArtifactStore16x16)
  }
  private val entropy = withReset(childReset) {
    Module(new HpezFp32EntropyByteScheduler16x16)
  }
  private val sideSerializer = withReset(childReset) {
    Module(new FixedInt32LittleEndianSerializer(FrameSamples))
  }

  private val stateReg = RegInit(Idle)
  private val sourceDescriptorReg = Reg(new DenseSideFrameMetadata(
    FrameSamples, FrameSamples, 16, SourceMetadataBits))
  private val artifactReg = Reg(new SparseHuffmanArtifactDescriptor(
    16, FrameSamples, FrameSamples, 265, 16))
  private val entropyReg = Reg(new SparseHuffmanEntropyBitCountResult(
    FrameSamples, FrameSamples, 16, 16))
  private val artifactHeldReg = RegInit(false.B)
  private val entropyHeldReg = RegInit(false.B)
  private val sideReadIndexReg = RegInit(0.U(9.W))
  private val sideReadPendingReg = RegInit(false.B)
  private val entropyDoneReg = RegInit(false.B)
  private val sideDoneReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  abortChildrenReg := false.B
  errorValidReg := false.B

  source.io.config.valid := io.config.valid && stateReg === Idle
  source.io.config.bits := io.config.bits
  io.config.ready := stateReg === Idle && source.io.config.ready
  source.io.in.valid := io.in.valid && stateReg === AwaitSourceDescriptor
  source.io.in.bits := io.in.bits
  io.in.ready := stateReg === AwaitSourceDescriptor && source.io.in.ready

  entropy.io.descriptor.valid :=
    stateReg === AwaitSourceDescriptor && source.io.descriptor.valid
  entropy.io.descriptor.bits := source.io.descriptor.bits
  source.io.descriptor.ready :=
    stateReg === AwaitSourceDescriptor && entropy.io.descriptor.ready

  source.io.denseRead.valid := entropy.io.denseRead.valid
  source.io.denseRead.bits := entropy.io.denseRead.bits
  entropy.io.denseRead.ready := source.io.denseRead.ready
  entropy.io.denseIn.valid := source.io.denseOut.valid
  entropy.io.denseIn.bits := source.io.denseOut.bits
  source.io.denseOut.ready := entropy.io.denseIn.ready

  entropy.io.artifact.ready := stateReg === Analyze && !artifactHeldReg
  entropy.io.entropy.ready := stateReg === Analyze && !entropyHeldReg
  when(entropy.io.artifact.fire) {
    artifactReg := entropy.io.artifact.bits
    artifactHeldReg := true.B
  }
  when(entropy.io.entropy.fire) {
    entropyReg := entropy.io.entropy.bits
    entropyHeldReg := true.B
  }

  private val analysisMismatch =
    artifactReg.frameId =/= sourceDescriptorReg.frameId ||
      artifactReg.symbolCount =/= FrameSamples.U ||
      artifactReg.metadata(255, 0) =/= sourceDescriptorReg.metadata ||
      artifactReg.metadata(264, 256) =/= sourceDescriptorReg.sideCount ||
      entropyReg.frameId =/= sourceDescriptorReg.frameId ||
      entropyReg.symbolCount =/= FrameSamples.U ||
      entropyReg.entryCount =/= artifactReg.entryCount ||
      artifactReg.nodeCount =/= ((artifactReg.entryCount << 1) - 1.U)

  io.descriptor.valid := stateReg === PublishDescriptor
  io.descriptor.bits.frameId := sourceDescriptorReg.frameId
  io.descriptor.bits.sampleCount := sourceDescriptorReg.denseCount
  io.descriptor.bits.huffmanEntryCount := artifactReg.entryCount
  io.descriptor.bits.huffmanNodeCount := artifactReg.nodeCount
  io.descriptor.bits.treeByteCount :=
    artifactReg.nodeCount + (artifactReg.entryCount << 1)
  io.descriptor.bits.entropyBitCount := entropyReg.bitCount
  io.descriptor.bits.entropyByteCount := (entropyReg.bitCount + 7.U) >> 3
  io.descriptor.bits.unpredictableCount := sourceDescriptorReg.sideCount
  io.descriptor.bits.unpredictableByteCount :=
    sourceDescriptorReg.sideCount << 2
  (0 until 4).foreach { level =>
    io.descriptor.bits.levelErrorBoundBits(level) :=
      sourceDescriptorReg.metadata(64 * level + 63, 64 * level)
  }

  private val launchReady =
    entropy.io.reuse.ready && sideSerializer.io.cfg.ready
  entropy.io.reuse.valid := stateReg === LaunchPayload && launchReady
  entropy.io.reuse.bits.frameId := sourceDescriptorReg.frameId
  entropy.io.reuse.bits.encode := true.B
  sideSerializer.io.cfg.valid := stateReg === LaunchPayload && launchReady
  sideSerializer.io.cfg.bits.frameId := sourceDescriptorReg.frameId
  sideSerializer.io.cfg.bits.itemCount := sourceDescriptorReg.sideCount

  source.io.sideRead.valid :=
    stateReg === StreamPayload && !sideReadPendingReg &&
      sideReadIndexReg < sourceDescriptorReg.sideCount
  source.io.sideRead.bits := sideReadIndexReg(7, 0)
  sideSerializer.io.in.valid :=
    stateReg === StreamPayload && source.io.sideOut.valid
  sideSerializer.io.in.bits := source.io.sideOut.bits.data
  source.io.sideOut.ready :=
    stateReg === StreamPayload && sideSerializer.io.in.ready

  io.treeBytes.valid :=
    stateReg === StreamPayload && entropy.io.treeBytes.valid
  io.treeBytes.bits := entropy.io.treeBytes.bits
  entropy.io.treeBytes.ready :=
    stateReg === StreamPayload && io.treeBytes.ready
  io.entropyBytes.valid :=
    stateReg === StreamPayload && entropy.io.entropyBytes.valid
  io.entropyBytes.bits := entropy.io.entropyBytes.bits
  entropy.io.entropyBytes.ready :=
    stateReg === StreamPayload && io.entropyBytes.ready
  io.unpredictableBytes.valid :=
    stateReg === StreamPayload && sideSerializer.io.out.valid
  io.unpredictableBytes.bits := sideSerializer.io.out.bits
  sideSerializer.io.out.ready :=
    stateReg === StreamPayload && io.unpredictableBytes.ready

  private val entropyCompletes =
    stateReg === StreamPayload && entropy.io.complete.valid
  private val sideCompletes =
    stateReg === StreamPayload && io.unpredictableBytes.fire &&
      io.unpredictableBytes.bits.frameEnd
  private val allPayloadComplete =
    (entropyDoneReg || entropyCompletes) &&
      (sideDoneReg || sideCompletes)

  entropy.io.release.valid :=
    stateReg === Release && source.io.release.ready
  entropy.io.release.bits := sourceDescriptorReg.frameId
  source.io.release.valid :=
    stateReg === Release && entropy.io.release.ready
  source.io.release.bits := sourceDescriptorReg.frameId

  when(stateReg === Idle && source.io.config.fire) {
    stateReg := AwaitSourceDescriptor
    artifactHeldReg := false.B
    entropyHeldReg := false.B
    sideReadIndexReg := 0.U
    sideReadPendingReg := false.B
    entropyDoneReg := false.B
    sideDoneReg := false.B
  }
  when(source.io.descriptor.fire) {
    sourceDescriptorReg := source.io.descriptor.bits
    stateReg := Analyze
  }
  when(stateReg === Analyze && artifactHeldReg && entropyHeldReg) {
    when(analysisMismatch) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      abortChildrenReg := true.B
      stateReg := Idle
      artifactHeldReg := false.B
      entropyHeldReg := false.B
    }.otherwise {
      stateReg := PublishDescriptor
    }
  }
  when(io.descriptor.fire) {
    stateReg := LaunchPayload
  }
  when(stateReg === LaunchPayload && launchReady) {
    stateReg := StreamPayload
    sideDoneReg := sourceDescriptorReg.sideCount === 0.U
  }
  when(source.io.sideRead.fire) {
    sideReadPendingReg := true.B
    sideReadIndexReg := sideReadIndexReg + 1.U
  }
  when(source.io.sideOut.fire) {
    sideReadPendingReg := false.B
  }
  when(entropyCompletes) { entropyDoneReg := true.B }
  when(sideCompletes) { sideDoneReg := true.B }
  when(stateReg === StreamPayload && allPayloadComplete) {
    stateReg := Release
  }
  when(stateReg === Release && source.io.release.fire &&
      entropy.io.release.fire) {
    stateReg := Idle
    artifactHeldReg := false.B
    entropyHeldReg := false.B
    sideReadIndexReg := 0.U
    sideReadPendingReg := false.B
    entropyDoneReg := false.B
    sideDoneReg := false.B
  }

  private val childErrors = Seq(
    source.io.error, entropy.io.error, sideSerializer.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  when(childError) {
    errorValidReg := true.B
    errorStatusReg := childErrorStatus
    abortChildrenReg := true.B
    stateReg := Idle
    artifactHeldReg := false.B
    entropyHeldReg := false.B
    sideReadIndexReg := 0.U
    sideReadPendingReg := false.B
    entropyDoneReg := false.B
    sideDoneReg := false.B
  }

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= Idle || source.io.busy || entropy.io.busy ||
    sideSerializer.io.busy || abortChildrenReg
}

object EmitHpezFp32EntropyPayloadBuilder16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32EntropyPayloadBuilder16x16,
    Array(
      "--target-dir",
      "build/hpez_fp32_entropy_payload_builder16x16"))
}
