/*
 * ReMoZ | szp | SzpFp32Codec
 *
 * Complete selected-profile upstream SZp FP32 compressor.
 * - Definitions: SzpFp32Compressor, SzpFp32Decompressor, EmitSzpFp32Compressor4096.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{BytePacker, ByteUnpacker}
import modularhwcomp.families.szp._
import modularhwcomp.formats.szp._
import modularhwcomp.protocol._

/**
  * Complete selected-profile upstream SZp FP32 compressor.
  *
  * This is the upstream non-random-access, one-thread, absolute-error profile:
  * binary32 reciprocal followed by binary64 product quantization, signed int32 adjacent deltas,
  * fixed 64-delta blocks, MSB-first signs, and the upstream two-region
  * magnitude layout. Only implementation architecture changes; emitted bytes
  * are compared directly with the pinned software implementation. The exact
  * decoder reconstruction is checked before accepting each quantized index.
  * A failed frame must be discarded, including any prefix already transferred.
  */
class SzpFp32Compressor(
    val maxFrameSamples: Int = 4096,
    val outBytes: Int = 4,
    val moduleId: Int = 0x5350,
    val useSingleStageQuantizerConverter: Boolean = false,
    val usePipelinedReconstructionMultiplier: Boolean = false,
    val expediteExactNormalScale: Boolean = false
) extends Module {
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))
  private val BlockSize = SzpFp32HeaderConstants.BlockSize

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzpFp32CodecConfig))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  private val childReset = reset.asBool || pipelineResetReg
  private val quant = withReset(childReset) {
    Module(new SzpFp32Quantizer(useSingleStageQuantizerConverter,
      usePipelinedReconstructionMultiplier, expediteExactNormalScale))
  }
  private val delta = withReset(childReset) {
    Module(new SzpSignedQuantizedDeltaEncoder)
  }
  private val split = withReset(childReset) {
    Module(new SzpSignMagnitudeSplitter)
  }
  private val collector = withReset(childReset) {
    Module(new SzpSignMagnitudeBlockCollector(BlockSize))
  }
  private val width = withReset(childReset) {
    Module(new SzpUpstreamMagnitudeBitWidthSequential(BlockSize))
  }
  private val signPack = withReset(childReset) {
    Module(new SzpSignPacker(BlockSize))
  }
  private val magnitudePack = withReset(childReset) {
    Module(new SzpMagnitudePackStage(BlockSize, useSequential = true))
  }
  private val header = withReset(childReset) {
    Module(new SzpFp32HeaderSerializer)
  }
  private val serializer = withReset(childReset) {
    Module(new SzpBlockSerializer(BlockSize))
  }
  private val bytePack = withReset(childReset) { Module(new BytePacker(outBytes)) }

  delta.io.in <> quant.io.out
  collector.io.in <> split.io.out
  width.io.in <> collector.io.out
  signPack.io.in <> width.io.out
  magnitudePack.io.in <> signPack.io.out
  serializer.io.in <> magnitudePack.io.out

  private val activeReg = RegInit(false.B)
  private val resultValidReg = RegInit(false.B)
  private val configReg = Reg(new SzpFp32CodecConfig)
  private val headerCfgPendingReg = RegInit(false.B)
  private val quantCfgPendingReg = RegInit(false.B)
  private val blockCfgPendingReg = RegInit(false.B)
  private val headerPhaseReg = RegInit(false.B)
  private val expectedItemsReg = Reg(UInt(64.W))
  private val inputItemsReg = RegInit(0.U(64.W))
  private val outputBytesReg = RegInit(0.U(64.W))
  private val blockCountReg = RegInit(0.U(32.W))
  private val resultReg = Reg(new FrameResult(1))
  // On failure, retire an already offered output beat before publishing the
  // abort. This preserves ready/valid stability even when the sink is stalled;
  // no further prefix bytes can leak after the terminal error result.
  private val abortPendingReg = RegInit(false.B)
  private val abortDrainReg = RegInit(false.B)
  private val abortStatusReg = Reg(StreamStatus())
  private val outputEnabled = activeReg && (!abortPendingReg || abortDrainReg)
  io.out.valid := outputEnabled && bytePack.io.out.valid
  io.out.bits := bytePack.io.out.bits
  bytePack.io.out.ready := outputEnabled && io.out.ready

  io.cfg.ready := !activeReg && !resultValidReg &&
    !headerCfgPendingReg && !quantCfgPendingReg && !blockCfgPendingReg &&
    !pipelineResetReg && !abortPendingReg
  header.io.cfg.valid := headerCfgPendingReg
  header.io.cfg.bits := configReg
  when(header.io.cfg.fire) { headerCfgPendingReg := false.B }
  quant.io.cfg.valid := quantCfgPendingReg
  quant.io.cfg.bits.frameId := configReg.frame.frameId
  quant.io.cfg.bits.errorBoundBits := configReg.errorBoundBits
  when(quant.io.cfg.fire) { quantCfgPendingReg := false.B }
  collector.io.cfg.valid := blockCfgPendingReg
  collector.io.cfg.bits.frameId := configReg.frame.frameId
  collector.io.cfg.bits.blockSize := BlockSize.U
  when(collector.io.cfg.fire) { blockCfgPendingReg := false.B }

  private val configured =
    !headerCfgPendingReg && !quantCfgPendingReg && !blockCfgPendingReg
  quant.io.in.valid := activeReg && !abortPendingReg && configured && io.in.valid
  quant.io.in.bits := io.in.bits
  io.in.ready := activeReg && !abortPendingReg && configured && quant.io.in.ready

  private val firstCode = delta.io.out.bits.frameStart
  header.io.first.valid := delta.io.out.valid && firstCode
  header.io.first.bits.codes(0) := delta.io.out.bits.codes(0)(31, 0)
  header.io.first.bits.nCodes := delta.io.out.bits.nCodes
  header.io.first.bits.frameStart := delta.io.out.bits.frameStart
  header.io.first.bits.frameEnd := delta.io.out.bits.frameEnd
  // The shared delta transport is 33 bits wide, but the selected upstream C
  // implementation subtracts/negates signed int32 values. Reject overflow and
  // INT_MIN rather than silently advertising a wider, non-upstream algorithm.
  private val signedDelta = delta.io.out.bits.codes(0).asSInt
  private val deltaOverflow = !firstCode &&
    (signedDelta < (-2147483647L).S(33.W) ||
      signedDelta > 2147483647L.S(33.W))
  private val deltaError = delta.io.out.valid && deltaOverflow
  split.io.in.valid := delta.io.out.valid && !firstCode && !deltaOverflow
  split.io.in.bits := delta.io.out.bits
  delta.io.out.ready := Mux(deltaOverflow, true.B, Mux(firstCode,
    header.io.first.ready, split.io.in.ready))

  bytePack.io.in.valid := !abortPendingReg && Mux(headerPhaseReg,
    header.io.out.valid, serializer.io.out.valid)
  bytePack.io.in.bits := Mux(headerPhaseReg,
    header.io.out.bits, serializer.io.out.bits)
  header.io.out.ready := !abortPendingReg && headerPhaseReg && bytePack.io.in.ready
  serializer.io.out.ready := !abortPendingReg && !headerPhaseReg && bytePack.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  when(io.cfg.fire) {
    val frame = io.cfg.bits.frame
    val bound = io.cfg.bits.errorBoundBits
    val supported =
      frame.contractVersion === ProtocolVersion.current.U &&
        frame.inputCountKnown && frame.sourceCountKnown &&
        frame.inputItemCount === frame.sourceItemCount &&
        frame.sourceItemCount >= 1.U &&
        frame.sourceItemCount <= maxFrameSamples.U &&
        frame.elementBits === 32.U && !frame.signedData &&
        frame.flags === 0.U && !bound(31) &&
        bound(30, 23) =/= 255.U && bound(30, 0).orR
    configReg := io.cfg.bits
    expectedItemsReg := frame.sourceItemCount
    inputItemsReg := 0.U
    outputBytesReg := 0.U
    blockCountReg := 0.U
    when(supported) {
      activeReg := true.B
      headerCfgPendingReg := true.B
      quantCfgPendingReg := true.B
      blockCfgPendingReg := frame.sourceItemCount > 1.U
      headerPhaseReg := true.B
    }.otherwise {
      activeReg := false.B
      resultReg.frameId := frame.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  when(header.io.done) { headerPhaseReg := false.B }
  when(io.in.fire) {
    val next = inputItemsReg + 1.U
    assert(io.in.bits.nSamples === 1.U)
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U))
    assert(next <= expectedItemsReg)
    assert(io.in.bits.frameEnd === (next === expectedItemsReg))
    inputItemsReg := next
  }
  when(serializer.io.in.fire) { blockCountReg := blockCountReg + 1.U }
  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputItemsReg === expectedItemsReg)
      activeReg := false.B
      resultReg.frameId := configReg.frame.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputItemsReg
      resultReg.outputItems(0) := nextBytes
      resultReg.outputBytes(0) := nextBytes
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }
  }

  private val arithmeticError = quant.io.error.valid || split.io.error.valid || deltaError
  when(arithmeticError && !abortPendingReg) {
    abortPendingReg := true.B
    abortDrainReg := io.out.valid && !io.out.ready
    abortStatusReg := Mux(quant.io.error.valid, quant.io.error.bits,
      Mux(deltaError, StreamStatus.ArithmeticOverflow, split.io.error.bits))
    headerCfgPendingReg := false.B
    quantCfgPendingReg := false.B
    blockCfgPendingReg := false.B
  }
  when(abortPendingReg && (!abortDrainReg || io.out.fire)) {
    pipelineResetReg := true.B
    activeReg := false.B
    abortPendingReg := false.B
    abortDrainReg := false.B
    headerCfgPendingReg := false.B
    quantCfgPendingReg := false.B
    blockCfgPendingReg := false.B
    resultReg.frameId := configReg.frame.frameId
    resultReg.status := abortStatusReg
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItemsReg
    resultReg.outputItems(0) := outputBytesReg + Mux(io.out.fire, io.out.bits.nBytes, 0.U)
    resultReg.outputBytes(0) := outputBytesReg + Mux(io.out.fire, io.out.bits.nBytes, 0.U)
    resultReg.blockCount := blockCountReg
    resultValidReg := true.B
  }

  // Preserve the constructor used by clients compiled before the opt-in alternative.
  def this(cap: Int, bus: Int, id: Int, singleStage: Boolean) =
    this(cap, bus, id, singleStage, false, false)
  def this(cap: Int, bus: Int, id: Int, singleStage: Boolean, pipelined: Boolean) =
    this(cap, bus, id, singleStage, pipelined, false)
}

/** Complete validating inverse of [[SzpFp32Compressor]]. */
class SzpFp32Decompressor(
    val maxFrameSamples: Int = 4096,
    val inBytes: Int = 4,
    val moduleId: Int = 0x5351,
    val usePipelinedDequantizerMultiplier: Boolean = false,
    val expediteExactNormalScale: Boolean = false
) extends Module {
  def this(capacity: Int, bus: Int, id: Int, pipeline: Boolean) =
    this(capacity, bus, id, pipeline, false)
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(inBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))
  private val BlockSize = SzpFp32HeaderConstants.BlockSize

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out = Decoupled(new SampleBeat(1, 32))
    val result = Decoupled(new FrameResult(1))
  })

  private val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  private val childReset = reset.asBool || pipelineResetReg
  private val byteUnpack = withReset(childReset) { Module(new ByteUnpacker(inBytes)) }
  private val header = withReset(childReset) { Module(new SzpFp32HeaderParser) }
  private val parser = withReset(childReset) { Module(new SzpBlockParser(BlockSize)) }
  private val magnitudeUnpack = withReset(childReset) {
    Module(new SzpMagnitudeUnpackStage(
      BlockSize, useSequential = false, useShiftReservoir = true))
  }
  private val signUnpack = withReset(childReset) {
    Module(new SzpSignUnpackStage(BlockSize, useSequential = true))
  }
  private val expander = withReset(childReset) {
    Module(new SzpSignMagnitudeBlockExpandStage(BlockSize, useShift = true))
  }
  private val join = withReset(childReset) { Module(new SzpSignMagnitudeJoiner) }
  private val delta = withReset(childReset) {
    Module(new SzpSignedQuantizedDeltaDecoder)
  }
  private val dequant = withReset(childReset) {
    Module(new SzpFp32Dequantizer(
      usePipelinedMultiplier = usePipelinedDequantizerMultiplier,
      expediteExactNormalScale = expediteExactNormalScale))
  }

  magnitudeUnpack.io.in <> parser.io.out
  signUnpack.io.in <> magnitudeUnpack.io.out
  expander.io.in <> signUnpack.io.out
  join.io.in <> expander.io.out
  dequant.io.in <> delta.io.out

  private val activeReg = RegInit(false.B)
  private val resultValidReg = RegInit(false.B)
  private val frameIdReg = Reg(UInt(16.W))
  private val bodyPhaseReg = RegInit(false.B)
  private val headerCfgPendingReg = RegInit(false.B)
  private val parserCfgPendingReg = RegInit(false.B)
  private val dequantCfgPendingReg = RegInit(false.B)
  private val q0PendingReg = RegInit(false.B)
  private val q0Reg = Reg(UInt(32.W))
  private val boundReg = Reg(UInt(32.W))
  private val inputCountKnownReg = RegInit(false.B)
  private val expectedBytesReg = Reg(UInt(64.W))
  private val sourceCountReg = Reg(UInt(64.W))
  private val inputBytesReg = RegInit(0.U(64.W))
  private val outputItemsReg = RegInit(0.U(64.W))
  private val blockCountReg = RegInit(0.U(32.W))
  private val resultReg = Reg(new FrameResult(1))
  // Preserve an already offered sample across a downstream stall before
  // publishing an abort. Nothing may appear after the terminal result.
  private val abortPendingReg = RegInit(false.B)
  private val abortDrainReg = RegInit(false.B)
  private val abortStatusReg = Reg(StreamStatus())
  private val outputEnabled = activeReg && (!abortPendingReg || abortDrainReg)
  io.out.valid := outputEnabled && dequant.io.out.valid
  io.out.bits := dequant.io.out.bits
  dequant.io.out.ready := outputEnabled && io.out.ready

  io.cfg.ready := !activeReg && !resultValidReg && !headerCfgPendingReg &&
    !parserCfgPendingReg && !dequantCfgPendingReg && !q0PendingReg &&
    !pipelineResetReg && !abortPendingReg
  header.io.cfg.valid := headerCfgPendingReg
  header.io.cfg.bits.frameId := frameIdReg
  header.io.cfg.bits.sourceItemCount := sourceCountReg
  when(header.io.cfg.fire) { headerCfgPendingReg := false.B }
  parser.io.cfg.valid := parserCfgPendingReg
  parser.io.cfg.bits.frameId := frameIdReg
  parser.io.cfg.bits.sourceItemCount := sourceCountReg
  parser.io.cfg.bits.blockSize := BlockSize.U
  when(parser.io.cfg.fire) { parserCfgPendingReg := false.B }
  dequant.io.cfg.valid := dequantCfgPendingReg
  dequant.io.cfg.bits.frameId := frameIdReg
  dequant.io.cfg.bits.errorBoundBits := boundReg
  when(dequant.io.cfg.fire) { dequantCfgPendingReg := false.B }

  byteUnpack.io.in.valid := activeReg && !abortPendingReg && io.in.valid
  byteUnpack.io.in.bits := io.in.bits
  io.in.ready := activeReg && !abortPendingReg && byteUnpack.io.in.ready
  header.io.in.valid := activeReg && !abortPendingReg && !bodyPhaseReg &&
    !headerCfgPendingReg && byteUnpack.io.out.valid
  header.io.in.bits := byteUnpack.io.out.bits
  private val bodyConfigured = !parserCfgPendingReg
  parser.io.in.valid := activeReg && !abortPendingReg && bodyPhaseReg && bodyConfigured &&
    byteUnpack.io.out.valid
  parser.io.in.bits := byteUnpack.io.out.bits
  byteUnpack.io.out.ready := activeReg && !abortPendingReg && Mux(bodyPhaseReg,
    bodyConfigured && parser.io.in.ready,
    !headerCfgPendingReg && header.io.in.ready)
  header.io.out.ready := activeReg && !abortPendingReg

  private val q0Code = Wire(new CodeBeat(1, SzpConstants.DeltaBits))
  q0Code.codes(0) := Cat(q0Reg(31), q0Reg)
  q0Code.nCodes := 1.U
  q0Code.frameStart := true.B
  q0Code.frameEnd := sourceCountReg === 1.U
  // Stop accepting residuals after an error, including the cycle before child reset.
  private val acceptDelta = activeReg && !abortPendingReg && !pipelineResetReg
  delta.io.in.valid := acceptDelta && Mux(q0PendingReg, true.B, join.io.out.valid)
  delta.io.in.bits := Mux(q0PendingReg, q0Code, join.io.out.bits)
  join.io.out.ready := acceptDelta && !q0PendingReg && delta.io.in.ready
  when(delta.io.in.fire && q0PendingReg) { q0PendingReg := false.B }

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.sourceCountKnown && io.cfg.bits.sourceItemCount >= 1.U &&
        io.cfg.bits.sourceItemCount <= maxFrameSamples.U &&
        io.cfg.bits.elementBits === 32.U && !io.cfg.bits.signedData &&
        io.cfg.bits.flags === 0.U &&
        (!io.cfg.bits.inputCountKnown ||
          io.cfg.bits.inputItemCount >= SzpFp32HeaderConstants.PrefixBytes.U)
    frameIdReg := io.cfg.bits.frameId
    sourceCountReg := io.cfg.bits.sourceItemCount
    inputCountKnownReg := io.cfg.bits.inputCountKnown
    expectedBytesReg := io.cfg.bits.inputItemCount
    inputBytesReg := 0.U
    outputItemsReg := 0.U
    blockCountReg := 0.U
    bodyPhaseReg := false.B
    q0PendingReg := false.B
    when(supported) {
      activeReg := true.B
      headerCfgPendingReg := true.B
    }.otherwise {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  when(io.in.fire) {
    val next = inputBytesReg + io.in.bits.nBytes
    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U)
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U))
    when(inputCountKnownReg) {
      assert(next <= expectedBytesReg)
      when(io.in.bits.frameEnd) { assert(next === expectedBytesReg) }
    }
    inputBytesReg := next
  }
  when(header.io.out.fire) {
    boundReg := header.io.out.bits.errorBoundBits
    q0Reg := header.io.out.bits.firstQuantBits
    q0PendingReg := true.B
    dequantCfgPendingReg := true.B
    when(sourceCountReg > 1.U) {
      parserCfgPendingReg := true.B
      bodyPhaseReg := true.B
    }
  }
  when(parser.io.out.fire) { blockCountReg := blockCountReg + 1.U }
  when(io.out.fire) {
    val next = outputItemsReg + 1.U
    val lengthFailure = next > sourceCountReg ||
      (next === sourceCountReg && !io.out.bits.frameEnd) ||
      (io.out.bits.frameEnd && next =/= sourceCountReg)
    outputItemsReg := next
    when(lengthFailure) {
      pipelineResetReg := true.B
      activeReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := StreamStatus.LengthMismatch
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := next
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }.elsewhen(io.out.bits.frameEnd) {
      activeReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := next
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }
  }

  private val childError = header.io.error.valid || parser.io.error.valid ||
    magnitudeUnpack.io.error.valid || signUnpack.io.error.valid ||
    join.io.error.valid || delta.io.error.valid || dequant.io.error.valid
  private val childStatus = MuxCase(StreamStatus.InternalError, Seq(
    header.io.error.valid -> header.io.error.bits,
    parser.io.error.valid -> parser.io.error.bits,
    magnitudeUnpack.io.error.valid -> magnitudeUnpack.io.error.bits,
    signUnpack.io.error.valid -> signUnpack.io.error.bits,
    join.io.error.valid -> join.io.error.bits,
    delta.io.error.valid -> delta.io.error.bits,
    dequant.io.error.valid -> dequant.io.error.bits))
  when(activeReg && childError && !abortPendingReg) {
    abortPendingReg := true.B
    abortDrainReg := io.out.valid && !io.out.ready
    abortStatusReg := childStatus
    resultValidReg := false.B
    headerCfgPendingReg := false.B
    parserCfgPendingReg := false.B
    dequantCfgPendingReg := false.B
    q0PendingReg := false.B
  }
  when(abortPendingReg && (!abortDrainReg || io.out.fire)) {
    pipelineResetReg := true.B
    activeReg := false.B
    abortPendingReg := false.B
    abortDrainReg := false.B
    headerCfgPendingReg := false.B
    parserCfgPendingReg := false.B
    dequantCfgPendingReg := false.B
    q0PendingReg := false.B
    resultReg.frameId := frameIdReg
    resultReg.status := abortStatusReg
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg
    resultReg.outputItems(0) := outputItemsReg + Mux(io.out.fire, 1.U, 0.U)
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := blockCountReg
    resultValidReg := true.B
  }
}

object EmitSzpFp32Compressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpFp32Compressor(useSingleStageQuantizerConverter = true),
    Array("--target-dir", "build/szp_fp32_compressor_4096"))
}

/** Emits the byte-identical staged-cast comparison baseline. */
object EmitSzpFp32CompressorStagedConverter4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpFp32Compressor(useSingleStageQuantizerConverter = false),
    Array("--target-dir", "build/szp_fp32_compressor_staged_converter_4096"))
}

/** Emits the exact compressor candidate with the low-latency int32 cast. */
object EmitSzpFp32CompressorSingleStageConverter4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpFp32Compressor(useSingleStageQuantizerConverter = true),
    Array("--target-dir",
      "build/szp_fp32_compressor_single_stage_converter_4096"))
}

object EmitSzpFp32Decompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpFp32Decompressor,
    Array("--target-dir", "build/szp_fp32_decompressor_4096"))
}

/** Emits the controlled complete-inverse treatment with a pipelined FP32 multiply service. */
object EmitSzpFp32DecompressorPipelinedMultiply4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpFp32Decompressor(usePipelinedDequantizerMultiplier = true),
    Array("--target-dir",
      "build/szp_fp32_decompressor_pipelined_multiply_4096"))
}
