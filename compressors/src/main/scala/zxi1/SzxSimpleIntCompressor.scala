/*
 * ReMoZ | zxi1 | SzxSimpleIntCompressor
 *
 * - Inputs: cfg (SzxCodecConfig), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.blocking.{BlockCollector, BlockScheduler}
import modularhwcomp.formats.szx.{SzxHeaderSerializer, SzxOffsetBlockSerializer}
import modularhwcomp.protocol._
import modularhwcomp.quantization.ParallelIterativeBlockStepQuantizer
import modularhwcomp.statistics.SequentialBlockMinMax

/**
  * Reference-compatible unsigned integer `SZx_simple_INT` compressor.
  *
  * Unsigned 8/16/32-bit samples are divided into runtime-sized blocks, reduced
  * to rounded indices relative to their block minimum, fixed-width packed, and
  * serialized after the exact `ZXI1` header. Step one is lossless; larger
  * steps provide the same error-bounded behavior as the local C reference.
  */
class SzxSimpleIntCompressor(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val outBytes: Int = 4,
    val moduleId: Int = 200,
    val dividerQuotientBitsPerCycle: Int = 1,
    val dividerEnableEarlyExit: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits),
    "SzxSimpleIntCompressor supports integer widths 8, 16, and 32")
  require(maxBlockSize >= 1, "SzxSimpleIntCompressor maxBlockSize must be positive")
  require(outBytes >= 1, "SzxSimpleIntCompressor outBytes must be positive")
  require(moduleId >= 0 && moduleId < (1 << 16), "moduleId must fit in 16 bits")

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new SzxCodecConfig(maxBlockSize)))
    val in     = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out    = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val header     = Module(new SzxHeaderSerializer(maxBlockSize))
  private val scheduler  = Module(new BlockScheduler(sampleBits, maxBlockSize))
  private val collector  = Module(new BlockCollector(sampleBits, maxBlockSize))
  private val minMax = Module(
    new SequentialBlockMinMax(sampleBits, maxBlockSize, signedData = false)
  )
  private val quantizer  = Module(
    new ParallelIterativeBlockStepQuantizer(
      sampleBits,
      maxBlockSize,
      dividerQuotientBitsPerCycle = dividerQuotientBitsPerCycle,
      dividerEnableEarlyExit = dividerEnableEarlyExit)
  )
  private val serializer = Module(new SzxOffsetBlockSerializer(sampleBits, maxBlockSize))
  private val bytePack   = Module(new BytePacker(outBytes))

  collector.io.in <> scheduler.io.out
  minMax.io.in <> collector.io.out
  quantizer.io.in <> minMax.io.out
  serializer.io.in <> quantizer.io.out
  io.out <> bytePack.io.out

  val activeReg           = RegInit(false.B)
  val resultValidReg      = RegInit(false.B)
  val configReg           = Reg(new SzxCodecConfig(maxBlockSize))
  val headerCfgPendingReg = RegInit(false.B)
  val blockCfgPendingReg  = RegInit(false.B)
  val quantCfgPendingReg  = RegInit(false.B)
  val headerPhaseReg      = RegInit(false.B)
  val expectedItemsReg    = RegInit(0.U(64.W))
  val inputItemsReg       = RegInit(0.U(64.W))
  val outputBytesReg      = RegInit(0.U(64.W))
  val blockCountReg       = RegInit(0.U(32.W))
  val resultReg           = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !headerCfgPendingReg && !blockCfgPendingReg && !quantCfgPendingReg

  header.io.cfg.valid := headerCfgPendingReg
  header.io.cfg.bits  := configReg
  when(header.io.cfg.fire) {
    headerCfgPendingReg := false.B
  }

  scheduler.io.cfg.valid          := blockCfgPendingReg
  scheduler.io.cfg.bits.frameId   := configReg.frame.frameId
  scheduler.io.cfg.bits.blockSize := configReg.blockSize
  when(scheduler.io.cfg.fire) {
    blockCfgPendingReg := false.B
  }

  quantizer.io.cfg.valid          := quantCfgPendingReg
  quantizer.io.cfg.bits.frameId   := configReg.frame.frameId
  quantizer.io.cfg.bits.quantStep := configReg.quantStep
  when(quantizer.io.cfg.fire) {
    quantCfgPendingReg := false.B
  }

  val blockPathConfigured = !blockCfgPendingReg && !quantCfgPendingReg
  scheduler.io.in.valid := activeReg && blockPathConfigured && io.in.valid
  scheduler.io.in.bits  := io.in.bits
  io.in.ready           := activeReg && blockPathConfigured && scheduler.io.in.ready

  bytePack.io.in.valid := Mux(headerPhaseReg, header.io.out.valid, serializer.io.out.valid)
  bytePack.io.in.bits  := Mux(headerPhaseReg, header.io.out.bits, serializer.io.out.bits)
  header.io.out.ready     := headerPhaseReg && bytePack.io.in.ready
  serializer.io.out.ready := !headerPhaseReg && bytePack.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits  := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported = io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.frame.inputCountKnown && io.cfg.bits.frame.sourceCountKnown &&
      io.cfg.bits.frame.inputItemCount === io.cfg.bits.frame.sourceItemCount &&
      io.cfg.bits.frame.elementBits === sampleBits.U && !io.cfg.bits.frame.signedData &&
      io.cfg.bits.blockSize >= 1.U && io.cfg.bits.blockSize <= maxBlockSize.U &&
      io.cfg.bits.quantStep =/= 0.U

    configReg        := io.cfg.bits
    expectedItemsReg := io.cfg.bits.frame.sourceItemCount
    inputItemsReg    := 0.U
    outputBytesReg   := 0.U
    blockCountReg    := 0.U

    when(supported) {
      activeReg           := true.B
      headerCfgPendingReg := true.B
      blockCfgPendingReg  := io.cfg.bits.frame.sourceItemCount =/= 0.U
      quantCfgPendingReg  := io.cfg.bits.frame.sourceItemCount =/= 0.U
      headerPhaseReg      := true.B
    }.otherwise {
      activeReg                  := false.B
      resultReg.frameId          := io.cfg.bits.frame.frameId
      resultReg.status           := StreamStatus.UnsupportedConfig
      resultReg.sourceId         := moduleId.U
      resultReg.inputItems       := 0.U
      resultReg.outputItems(0)   := 0.U
      resultReg.outputBytes(0)   := 0.U
      resultReg.blockCount       := 0.U
      resultValidReg             := true.B
    }
  }

  when(header.io.done) {
    headerPhaseReg := false.B
  }

  when(io.in.fire) {
    val nextItems = inputItemsReg + 1.U
    assert(io.in.bits.nSamples === 1.U,
      "SzxSimpleIntCompressor: exactly one sample is required per beat")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "SzxSimpleIntCompressor: frameStart must mark exactly the first sample")
    assert(nextItems <= expectedItemsReg,
      "SzxSimpleIntCompressor: input exceeds the configured sample count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "SzxSimpleIntCompressor: frameEnd disagrees with the configured sample count")
    inputItemsReg := nextItems
  }

  when(serializer.io.in.fire) {
    blockCountReg := blockCountReg + 1.U
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputItemsReg === expectedItemsReg,
        "SzxSimpleIntCompressor: output ended before all input samples were accepted")
      activeReg                 := false.B
      resultReg.frameId         := configReg.frame.frameId
      resultReg.status          := StreamStatus.Success
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputItemsReg
      resultReg.outputItems(0)  := nextBytes
      resultReg.outputBytes(0)  := nextBytes
      resultReg.blockCount      := blockCountReg
      resultValidReg            := true.B
    }
  }
}

/** Emits the reference-compatible SZx simple integer compressor for RTL inspection. */
object EmitSzxSimpleIntCompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxSimpleIntCompressor(sampleBits = 32, maxBlockSize = 64, outBytes = 4),
    Array("--target-dir", "build/szx_simple_int_compressor")
  )
}

/** Emits the production UInt16 SZx compressor used for dataset characterization. */
object EmitSzxSimpleIntCompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxSimpleIntCompressor(sampleBits = 16, maxBlockSize = 64, outBytes = 4),
    Array("--target-dir", "build/szx_simple_int_compressor_uint16")
  )
}

/** Emits the exact radix-8 divider substitution without changing ZXI1 bytes. */
object EmitSzxSimpleIntCompressorUInt16Qpc3 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxSimpleIntCompressor(
      sampleBits = 16,
      maxBlockSize = 64,
      outBytes = 4,
      dividerQuotientBitsPerCycle = 3),
    Array("--target-dir", "build/szx_simple_int_compressor_uint16_qpc3")
  )
}
/** Emits the representative UInt8 numeric SZx compressor profile. */
object EmitSzxSimpleIntCompressorUInt8 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxSimpleIntCompressor(
      sampleBits = 8, maxBlockSize = 64, outBytes = 4),
    Array("--target-dir", "build/szx_simple_int_compressor_uint8")
  )
}
