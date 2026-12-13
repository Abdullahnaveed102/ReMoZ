/*
 * ReMoZ | szp | SzpSimpleIntDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ByteUnpacker
import modularhwcomp.families.szp.{
  SzpMagnitudeUnpackStage,
  SzpSignMagnitudeBlockExpandStage,
  SzpSignMagnitudeJoiner,
  SzpSignUnpackStage
}
import modularhwcomp.formats.szp.{SzpBlockParser, SzpHeaderParser}
import modularhwcomp.families.szp.SzpQuantizedDeltaDecoder
import modularhwcomp.protocol._
import modularhwcomp.families.szp.SzpRationalDequantizeStage

/** Complete validating inverse of SzpSimpleIntCompressor. */
class SzpSimpleIntDecompressor(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val inBytes: Int = 4,
    val moduleId: Int = 401,
    val useSequentialMagnitudeUnpacker: Boolean = false,
    val useIterativeRationalDequantizer: Boolean = false,
    val useShiftReservoirMagnitudeUnpacker: Boolean = false,
    val useShiftSignMagnitudeExpander: Boolean = false,
    val useSequentialSignUnpacker: Boolean = false,
    val rationalDividerQuotientBitsPerCycle: Int = 1
) extends Module {
  require(Seq(16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(inBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out    = Decoupled(new SampleBeat(1, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val byteUnpack = withReset(childReset) { Module(new ByteUnpacker(inBytes)) }
  private val header = withReset(childReset) { Module(new SzpHeaderParser(sampleBits, maxBlockSize)) }
  private val parser = withReset(childReset) { Module(new SzpBlockParser(maxBlockSize)) }
  private val magnitudeUnpack = withReset(childReset) {
    Module(
      new SzpMagnitudeUnpackStage(
        maxBlockSize,
        useSequentialMagnitudeUnpacker,
        useShiftReservoirMagnitudeUnpacker
      ))
  }
  private val signUnpack = withReset(childReset) {
    Module(new SzpSignUnpackStage(maxBlockSize, useSequentialSignUnpacker))
  }
  private val expander = withReset(childReset) {
    Module(
      new SzpSignMagnitudeBlockExpandStage(
        maxBlockSize,
        useShiftSignMagnitudeExpander
      ))
  }
  private val join = withReset(childReset) { Module(new SzpSignMagnitudeJoiner) }
  private val delta = withReset(childReset) { Module(new SzpQuantizedDeltaDecoder) }
  private val dequant = withReset(childReset) {
    Module(
      new SzpRationalDequantizeStage(
        sampleBits,
        useIterativeRationalDequantizer,
        rationalDividerQuotientBitsPerCycle
      ))
  }

  magnitudeUnpack.io.in <> parser.io.out
  signUnpack.io.in <> magnitudeUnpack.io.out
  expander.io.in <> signUnpack.io.out
  join.io.in <> expander.io.out
  dequant.io.in <> delta.io.out
  io.out <> dequant.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val bodyPhaseReg = RegInit(false.B)
  val headerCfgPendingReg = RegInit(false.B)
  val parserCfgPendingReg = RegInit(false.B)
  val dequantCfgPendingReg = RegInit(false.B)
  val q0PendingReg = RegInit(false.B)
  val q0Reg = RegInit(0.U(32.W))
  val inputCountKnownReg = RegInit(false.B)
  val expectedBytesReg = RegInit(0.U(64.W))
  val sourceCountReg = RegInit(0.U(64.W))
  val blockSizeReg = RegInit(0.U(log2Ceil(maxBlockSize + 1).W))
  val errNumerReg = RegInit(1.U(32.W))
  val errDenomReg = RegInit(1.U(32.W))
  val inputBytesReg = RegInit(0.U(64.W))
  val outputItemsReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg && !headerCfgPendingReg &&
    !parserCfgPendingReg && !dequantCfgPendingReg && !q0PendingReg

  header.io.cfg.valid := headerCfgPendingReg
  header.io.cfg.bits.frameId := frameIdReg
  header.io.cfg.bits.sourceItemCount := sourceCountReg
  when(header.io.cfg.fire) { headerCfgPendingReg := false.B }

  parser.io.cfg.valid := parserCfgPendingReg
  parser.io.cfg.bits.frameId := frameIdReg
  parser.io.cfg.bits.sourceItemCount := sourceCountReg
  parser.io.cfg.bits.blockSize := blockSizeReg
  when(parser.io.cfg.fire) { parserCfgPendingReg := false.B }

  dequant.io.cfg.valid := dequantCfgPendingReg
  dequant.io.cfg.bits.frameId := frameIdReg
  dequant.io.cfg.bits.errNumer := errNumerReg
  dequant.io.cfg.bits.errDenom := errDenomReg
  when(dequant.io.cfg.fire) { dequantCfgPendingReg := false.B }

  byteUnpack.io.in.valid := activeReg && io.in.valid
  byteUnpack.io.in.bits := io.in.bits
  io.in.ready := activeReg && byteUnpack.io.in.ready
  header.io.in.valid := activeReg && !bodyPhaseReg &&
    !headerCfgPendingReg && byteUnpack.io.out.valid
  header.io.in.bits := byteUnpack.io.out.bits
  val bodyConfigured = !parserCfgPendingReg
  parser.io.in.valid := activeReg && bodyPhaseReg && bodyConfigured && byteUnpack.io.out.valid
  parser.io.in.bits := byteUnpack.io.out.bits
  byteUnpack.io.out.ready := Mux(bodyPhaseReg,
    bodyConfigured && parser.io.in.ready, !headerCfgPendingReg && header.io.in.ready)

  header.io.out.ready := activeReg

  val q0Code = Wire(new CodeBeat(1, SzpConstants.DeltaBits))
  q0Code.codes(0) := Cat(0.U(1.W), q0Reg)
  q0Code.nCodes := 1.U
  q0Code.frameStart := true.B
  q0Code.frameEnd := sourceCountReg === 1.U
  delta.io.in.valid := Mux(q0PendingReg, true.B, join.io.out.valid)
  delta.io.in.bits := Mux(q0PendingReg, q0Code, join.io.out.bits)
  join.io.out.ready := !q0PendingReg && delta.io.in.ready
  when(delta.io.in.fire && q0PendingReg) { q0PendingReg := false.B }

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  when(io.cfg.fire) {
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.sourceCountKnown && io.cfg.bits.sourceItemCount >= 1.U &&
      io.cfg.bits.elementBits === sampleBits.U && !io.cfg.bits.signedData &&
      (!io.cfg.bits.inputCountKnown || io.cfg.bits.inputItemCount >= SzpConstants.HeaderBytes.U)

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
    val nextBytes = inputBytesReg + io.in.bits.nBytes
    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U)
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U))
    when(inputCountKnownReg) {
      assert(nextBytes <= expectedBytesReg)
      when(io.in.bits.frameEnd) { assert(nextBytes === expectedBytesReg) }
    }
    inputBytesReg := nextBytes
  }

  when(header.io.out.fire) {
    blockSizeReg := header.io.out.bits.blockSize
    errNumerReg := header.io.out.bits.errNumer
    errDenomReg := header.io.out.bits.errDenom
    q0Reg := header.io.out.bits.firstQuant
    q0PendingReg := true.B
    dequantCfgPendingReg := true.B
    when(sourceCountReg > 1.U) {
      parserCfgPendingReg := true.B
      bodyPhaseReg := true.B
    }
  }

  when(parser.io.out.fire) { blockCountReg := blockCountReg + 1.U }

  when(io.out.fire) {
    val nextItems = outputItemsReg + 1.U
    val lengthFailure = nextItems > sourceCountReg ||
      (nextItems === sourceCountReg && !io.out.bits.frameEnd) ||
      (io.out.bits.frameEnd && nextItems =/= sourceCountReg)
    outputItemsReg := nextItems
    when(lengthFailure) {
      pipelineResetReg := true.B
      activeReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := StreamStatus.LengthMismatch
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := nextItems
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }.elsewhen(io.out.bits.frameEnd) {
      activeReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := nextItems
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }
  }

  val childError = header.io.error.valid || parser.io.error.valid ||
    magnitudeUnpack.io.error.valid || signUnpack.io.error.valid ||
    join.io.error.valid || delta.io.error.valid || dequant.io.error.valid
  val childStatus = MuxCase(StreamStatus.InternalError, Seq(
    header.io.error.valid -> header.io.error.bits,
    parser.io.error.valid -> parser.io.error.bits,
    magnitudeUnpack.io.error.valid -> magnitudeUnpack.io.error.bits,
    signUnpack.io.error.valid -> signUnpack.io.error.bits,
    join.io.error.valid -> join.io.error.bits,
    delta.io.error.valid -> delta.io.error.bits,
    dequant.io.error.valid -> dequant.io.error.bits
  ))
  when(childError) {
    pipelineResetReg := true.B
    activeReg := false.B
    headerCfgPendingReg := false.B
    parserCfgPendingReg := false.B
    dequantCfgPendingReg := false.B
    q0PendingReg := false.B
    resultReg.frameId := frameIdReg
    resultReg.status := childStatus
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg
    resultReg.outputItems(0) := outputItemsReg
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := blockCountReg
    resultValidReg := true.B
  }
}

object EmitSzpSimpleIntDecompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntDecompressor(32, 64, 4),
    Array("--target-dir", "build/szp_simple_int_decompressor")
  )
}

object EmitSzpSimpleIntDecompressorSequentialMagnitudeCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntDecompressor(
      32, 64, 4,
      useSequentialMagnitudeUnpacker = true
    ),
    Array(
      "--target-dir",
      "build/szp_simple_int_decompressor_sequential_magnitude_candidate"
    )
  )
}

object EmitSzpSimpleIntDecompressorSequentialMagnitudeIterativeRationalCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntDecompressor(
      32,
      64,
      4,
      useSequentialMagnitudeUnpacker = true,
      useIterativeRationalDequantizer = true
    ),
    Array(
      "--target-dir",
      "build/szp_simple_int_decompressor_sequential_magnitude_iterative_rational_candidate"
    )
  )
}
