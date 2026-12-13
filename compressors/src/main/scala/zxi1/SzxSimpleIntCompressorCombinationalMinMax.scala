/*
 * ReMoZ | zxi1 | SzxSimpleIntCompressorCombinationalMinMax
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
import modularhwcomp.statistics.BlockMinMax

/**
  * Controlled P3 treatment for the ZXI1 min/max substitution study.
  *
  * This module is intentionally not a new codec or public-library profile. It
  * matches [[SzxSimpleIntCompressor]] except that the registered sequential
  * min/max service is replaced by the existing combinational `BlockMinMax`.
  * Both consume the same `SampleBlock` record and produce the same exact
  * unsigned `MinMaxBlock`; the experiment therefore isolates the architecture
  * tradeoff while requiring byte-identical ZXI1 output.
  */
class SzxSimpleIntCompressorCombinationalMinMax(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val outBytes: Int = 4,
    val moduleId: Int = 200
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits),
    "ZXI1 combinational treatment supports integer widths 8, 16, and 32")
  require(maxBlockSize >= 1,
    "ZXI1 combinational treatment maxBlockSize must be positive")
  require(outBytes >= 1,
    "ZXI1 combinational treatment outBytes must be positive")
  require(moduleId >= 0 && moduleId < (1 << 16),
    "ZXI1 combinational treatment moduleId must fit in 16 bits")

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new SzxCodecConfig(maxBlockSize)))
    val in     = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out    = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val header = Module(new SzxHeaderSerializer(maxBlockSize))
  private val scheduler = Module(new BlockScheduler(sampleBits, maxBlockSize))
  private val collector = Module(new BlockCollector(sampleBits, maxBlockSize))
  private val minMax = Module(
    new BlockMinMax(sampleBits, maxBlockSize, signedData = false)
  )
  private val quantizer = Module(
    new ParallelIterativeBlockStepQuantizer(sampleBits, maxBlockSize)
  )
  private val serializer = Module(
    new SzxOffsetBlockSerializer(sampleBits, maxBlockSize)
  )
  private val bytePack = Module(new BytePacker(outBytes))

  collector.io.in <> scheduler.io.out
  minMax.io.in <> collector.io.out
  quantizer.io.in <> minMax.io.out
  serializer.io.in <> quantizer.io.out
  io.out <> bytePack.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg = Reg(new SzxCodecConfig(maxBlockSize))
  val headerCfgPendingReg = RegInit(false.B)
  val blockCfgPendingReg = RegInit(false.B)
  val quantCfgPendingReg = RegInit(false.B)
  val headerPhaseReg = RegInit(false.B)
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputItemsReg = RegInit(0.U(64.W))
  val outputBytesReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !headerCfgPendingReg && !blockCfgPendingReg && !quantCfgPendingReg

  header.io.cfg.valid := headerCfgPendingReg
  header.io.cfg.bits := configReg
  when(header.io.cfg.fire) {
    headerCfgPendingReg := false.B
  }

  scheduler.io.cfg.valid := blockCfgPendingReg
  scheduler.io.cfg.bits.frameId := configReg.frame.frameId
  scheduler.io.cfg.bits.blockSize := configReg.blockSize
  when(scheduler.io.cfg.fire) {
    blockCfgPendingReg := false.B
  }

  quantizer.io.cfg.valid := quantCfgPendingReg
  quantizer.io.cfg.bits.frameId := configReg.frame.frameId
  quantizer.io.cfg.bits.quantStep := configReg.quantStep
  when(quantizer.io.cfg.fire) {
    quantCfgPendingReg := false.B
  }

  val blockPathConfigured = !blockCfgPendingReg && !quantCfgPendingReg
  scheduler.io.in.valid := activeReg && blockPathConfigured && io.in.valid
  scheduler.io.in.bits := io.in.bits
  io.in.ready := activeReg && blockPathConfigured && scheduler.io.in.ready

  bytePack.io.in.valid := Mux(
    headerPhaseReg, header.io.out.valid, serializer.io.out.valid)
  bytePack.io.in.bits := Mux(
    headerPhaseReg, header.io.out.bits, serializer.io.out.bits)
  header.io.out.ready := headerPhaseReg && bytePack.io.in.ready
  serializer.io.out.ready := !headerPhaseReg && bytePack.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.frame.inputCountKnown &&
      io.cfg.bits.frame.sourceCountKnown &&
      io.cfg.bits.frame.inputItemCount === io.cfg.bits.frame.sourceItemCount &&
      io.cfg.bits.frame.elementBits === sampleBits.U &&
      !io.cfg.bits.frame.signedData &&
      io.cfg.bits.blockSize >= 1.U &&
      io.cfg.bits.blockSize <= maxBlockSize.U &&
      io.cfg.bits.quantStep =/= 0.U

    configReg := io.cfg.bits
    expectedItemsReg := io.cfg.bits.frame.sourceItemCount
    inputItemsReg := 0.U
    outputBytesReg := 0.U
    blockCountReg := 0.U

    when(supported) {
      activeReg := true.B
      headerCfgPendingReg := true.B
      blockCfgPendingReg := io.cfg.bits.frame.sourceItemCount =/= 0.U
      quantCfgPendingReg := io.cfg.bits.frame.sourceItemCount =/= 0.U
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

  when(header.io.done) {
    headerPhaseReg := false.B
  }

  when(io.in.fire) {
    val nextItems = inputItemsReg + 1.U
    assert(io.in.bits.nSamples === 1.U,
      "ZXI1 combinational treatment requires one sample per beat")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "ZXI1 combinational treatment frameStart must mark the first sample")
    assert(nextItems <= expectedItemsReg,
      "ZXI1 combinational treatment input exceeds the configured count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "ZXI1 combinational treatment frameEnd disagrees with source count")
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
        "ZXI1 combinational treatment ended before all samples were accepted")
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
}

/** Emits the frozen UInt16 P3A treatment without changing production RTL. */
object EmitSzxSimpleIntCompressorUInt16CombinationalMinMax extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxSimpleIntCompressorCombinationalMinMax(
      sampleBits = 16, maxBlockSize = 64, outBytes = 4),
    Array("--target-dir",
      "build/szx_simple_int_compressor_uint16_combinational_minmax")
  )
}
