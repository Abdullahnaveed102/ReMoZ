/*
 * ReMoZ | szp | SzpSimpleIntCompressor
 *
 * - Inputs: cfg (SzpCodecConfig), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.families.szp.SzpSignMagnitudeBlockCollector
import modularhwcomp.families.szp.{
  SzpMagnitudePackStage,
  SzpSignMagnitudeSplitter,
  SzpSignPacker
}
import modularhwcomp.formats.szp.{SzpBlockSerializer, SzpHeaderSerializer}
import modularhwcomp.families.szp.SzpQuantizedDeltaEncoder
import modularhwcomp.protocol._
import modularhwcomp.families.szp.SzpRationalQuantizeStage
import modularhwcomp.families.szp.SzpMagnitudeBitWidthStage

/**
  * Complete bounded compressor for the project-local SZp simple integer format.
  *
  * Unsigned 16/32-bit samples are exact-rational quantized, delta predicted,
  * sign/magnitude split, runtime blocked, and serialized using the C reference's
  * MSB-first sign bits and two-region magnitude layout. The format requires at
  * least one source value because q0 is part of its 14-byte header.
  */
class SzpSimpleIntCompressor(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val outBytes: Int = 4,
    val moduleId: Int = 400,
    val useSequentialMagnitudePacker: Boolean = false,
    val useIterativeRationalQuantizer: Boolean = false,
    val useSequentialBitWidthDetector: Boolean = false,
    val rationalDividerQuotientBitsPerCycle: Int = 1
) extends Module {
  require(Seq(16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new SzpCodecConfig(maxBlockSize)))
    val in     = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out    = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val quant = withReset(childReset) {
    Module(
      new SzpRationalQuantizeStage(
        sampleBits,
        useIterativeRationalQuantizer,
        rationalDividerQuotientBitsPerCycle
      ))
  }
  private val delta = withReset(childReset) { Module(new SzpQuantizedDeltaEncoder) }
  private val split = withReset(childReset) { Module(new SzpSignMagnitudeSplitter) }
  private val collector = withReset(childReset) {
    Module(new SzpSignMagnitudeBlockCollector(maxBlockSize))
  }
  private val width = withReset(childReset) {
    Module(new SzpMagnitudeBitWidthStage(maxBlockSize, useSequentialBitWidthDetector))
  }
  private val signPack = withReset(childReset) { Module(new SzpSignPacker(maxBlockSize)) }
  private val magnitudePack = withReset(childReset) {
    Module(new SzpMagnitudePackStage(maxBlockSize, useSequentialMagnitudePacker))
  }
  private val header = withReset(childReset) { Module(new SzpHeaderSerializer(maxBlockSize)) }
  private val serializer = withReset(childReset) { Module(new SzpBlockSerializer(maxBlockSize)) }
  private val bytePack = withReset(childReset) { Module(new BytePacker(outBytes)) }

  delta.io.in <> quant.io.out
  collector.io.in <> split.io.out
  width.io.in <> collector.io.out
  signPack.io.in <> width.io.out
  magnitudePack.io.in <> signPack.io.out
  serializer.io.in <> magnitudePack.io.out
  io.out <> bytePack.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg = Reg(new SzpCodecConfig(maxBlockSize))
  val headerCfgPendingReg = RegInit(false.B)
  val quantCfgPendingReg = RegInit(false.B)
  val blockCfgPendingReg = RegInit(false.B)
  val headerPhaseReg = RegInit(false.B)
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputItemsReg = RegInit(0.U(64.W))
  val outputBytesReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !headerCfgPendingReg && !quantCfgPendingReg && !blockCfgPendingReg

  header.io.cfg.valid := headerCfgPendingReg
  header.io.cfg.bits := configReg
  when(header.io.cfg.fire) { headerCfgPendingReg := false.B }

  quant.io.cfg.valid := quantCfgPendingReg
  quant.io.cfg.bits.frameId := configReg.frame.frameId
  quant.io.cfg.bits.errNumer := configReg.errNumer
  quant.io.cfg.bits.errDenom := configReg.errDenom
  when(quant.io.cfg.fire) { quantCfgPendingReg := false.B }

  collector.io.cfg.valid := blockCfgPendingReg
  collector.io.cfg.bits.frameId := configReg.frame.frameId
  collector.io.cfg.bits.blockSize := configReg.blockSize
  when(collector.io.cfg.fire) { blockCfgPendingReg := false.B }

  val configured = !headerCfgPendingReg && !quantCfgPendingReg && !blockCfgPendingReg
  quant.io.in.valid := activeReg && configured && io.in.valid
  quant.io.in.bits := io.in.bits
  io.in.ready := activeReg && configured && quant.io.in.ready

  val firstCode = delta.io.out.bits.frameStart
  header.io.first.valid := delta.io.out.valid && firstCode
  header.io.first.bits := delta.io.out.bits
  split.io.in.valid := delta.io.out.valid && !firstCode
  split.io.in.bits := delta.io.out.bits
  delta.io.out.ready := Mux(firstCode, header.io.first.ready, split.io.in.ready)

  bytePack.io.in.valid := Mux(headerPhaseReg, header.io.out.valid, serializer.io.out.valid)
  bytePack.io.in.bits := Mux(headerPhaseReg, header.io.out.bits, serializer.io.out.bits)
  header.io.out.ready := headerPhaseReg && bytePack.io.in.ready
  serializer.io.out.ready := !headerPhaseReg && bytePack.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  when(io.cfg.fire) {
    val supported = io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.frame.inputCountKnown && io.cfg.bits.frame.sourceCountKnown &&
      io.cfg.bits.frame.inputItemCount === io.cfg.bits.frame.sourceItemCount &&
      io.cfg.bits.frame.sourceItemCount >= 1.U &&
      io.cfg.bits.frame.elementBits === sampleBits.U && !io.cfg.bits.frame.signedData &&
      io.cfg.bits.blockSize >= 1.U && io.cfg.bits.blockSize <= maxBlockSize.U &&
      io.cfg.bits.errNumer =/= 0.U && io.cfg.bits.errDenom =/= 0.U

    configReg := io.cfg.bits
    expectedItemsReg := io.cfg.bits.frame.sourceItemCount
    inputItemsReg := 0.U
    outputBytesReg := 0.U
    blockCountReg := 0.U
    when(supported) {
      activeReg := true.B
      headerCfgPendingReg := true.B
      quantCfgPendingReg := true.B
      blockCfgPendingReg := io.cfg.bits.frame.sourceItemCount > 1.U
      headerPhaseReg := true.B
    }.otherwise {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frame.frameId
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
    val nextItems = inputItemsReg + 1.U
    assert(io.in.bits.nSamples === 1.U)
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U))
    assert(nextItems <= expectedItemsReg)
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg))
    inputItemsReg := nextItems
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

  when(quant.io.error.valid || split.io.error.valid) {
    pipelineResetReg := true.B
    activeReg := false.B
    headerCfgPendingReg := false.B
    quantCfgPendingReg := false.B
    blockCfgPendingReg := false.B
    resultReg.frameId := configReg.frame.frameId
    resultReg.status := Mux(quant.io.error.valid, quant.io.error.bits, split.io.error.bits)
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItemsReg
    resultReg.outputItems(0) := outputBytesReg
    resultReg.outputBytes(0) := outputBytesReg
    resultReg.blockCount := blockCountReg
    resultValidReg := true.B
  }
}

object EmitSzpSimpleIntCompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntCompressor(32, 64, 4),
    Array("--target-dir", "build/szp_simple_int_compressor")
  )
}

object EmitSzpSimpleIntCompressorSequentialMagnitudeCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntCompressor(
      32, 64, 4,
      useSequentialMagnitudePacker = true
    ),
    Array(
      "--target-dir",
      "build/szp_simple_int_compressor_sequential_magnitude_candidate"
    )
  )
}

object EmitSzpSimpleIntCompressorSequentialMagnitudeIterativeRationalCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntCompressor(
      32,
      64,
      4,
      useSequentialMagnitudePacker = true,
      useIterativeRationalQuantizer = true
    ),
    Array(
      "--target-dir",
      "build/szp_simple_int_compressor_sequential_magnitude_iterative_rational_candidate"
    )
  )
}

object EmitSzpSimpleIntCompressorSequentialCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntCompressor(
      32,
      64,
      4,
      useSequentialMagnitudePacker = true,
      useIterativeRationalQuantizer = true,
      useSequentialBitWidthDetector = true
    ),
    Array(
      "--target-dir",
      "build/szp_simple_int_compressor_sequential_candidate"
    )
  )
}

/** Emits the selected SZp compressor with a four-bit exact divider step. */
object EmitSzpSimpleIntCompressorFourBitDividerCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntCompressor(
      32,
      64,
      4,
      useSequentialMagnitudePacker = true,
      useIterativeRationalQuantizer = true,
      useSequentialBitWidthDetector = true,
      rationalDividerQuotientBitsPerCycle = 4
    ),
    Array(
      "--target-dir",
      "build/szp_simple_int_compressor_four_bit_divider_candidate"
    )
  )
}

/** Emits the selected SZp compressor with a two-bit exact divider step. */
object EmitSzpSimpleIntCompressorTwoBitDividerCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntCompressor(
      32,
      64,
      4,
      useSequentialMagnitudePacker = true,
      useIterativeRationalQuantizer = true,
      useSequentialBitWidthDetector = true,
      rationalDividerQuotientBitsPerCycle = 2
    ),
    Array(
      "--target-dir",
      "build/szp_simple_int_compressor_two_bit_divider_candidate"
    )
  )
}
/** Emits the selected radix-4 SZp compressor for the native UInt16 dataset contract. */
object EmitSzpSimpleIntCompressorTwoBitDividerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntCompressor(
      16,
      64,
      4,
      useSequentialMagnitudePacker = true,
      useIterativeRationalQuantizer = true,
      useSequentialBitWidthDetector = true,
      rationalDividerQuotientBitsPerCycle = 2
    ),
    Array(
      "--target-dir", "build/szp_simple_int_compressor_two_bit_divider_uint16"
    )
  )
}
