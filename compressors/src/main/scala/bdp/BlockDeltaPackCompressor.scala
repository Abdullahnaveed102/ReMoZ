/*
 * ReMoZ | bdp | BlockDeltaPackCompressor
 *
 * - Inputs: cfg (BlockDeltaPackCodecConfig), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.blockdeltapack

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.blocking.{BlockCollector, BlockScheduler}
import modularhwcomp.coding.{BlockDeltaZigZagEncoder, FixedWidthBlockPacker}
import modularhwcomp.formats.blockdeltapack.{
  BlockDeltaPackBlockSerializer,
  BlockDeltaPackHeaderSerializer,
  BlockDeltaPackOffsetBlockSerializer
}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/**
  * Medium-weight lossless compressor composed from restartable block stages.
  *
  * Each block stores its first sample as an anchor, ZigZag maps adjacent
  * first-order deltas, and a block-local fixed width packs the resulting codes.
  * This is intentionally distinct from SZx's minimum-relative quantized index
  * path: temporal deltas restart at every independently decodable block.
  */
class BlockDeltaPackCompressor(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val outBytes: Int = 4,
    val signedData: Boolean = false,
    val useDirectSerializer: Boolean = true,
    val formatMagic: String = "BDP1",
    val omitAnchorLane: Boolean = false,
    val moduleId: Int = 620
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(formatMagic.length == 4)
  require(!omitAnchorLane || useDirectSerializer)
  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val codeBits = sampleBits + 1

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockDeltaPackCodecConfig(maxBlockSize)))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val header = Module(new BlockDeltaPackHeaderSerializer(
    maxBlockSize, formatMagic))
  private val scheduler = Module(new BlockScheduler(sampleBits, maxBlockSize))
  private val collector = Module(new BlockCollector(sampleBits, maxBlockSize))
  private val delta = Module(
    new BlockDeltaZigZagEncoder(sampleBits, maxBlockSize, signedData))
  private val bytePack = Module(new BytePacker(outBytes))

  collector.io.in <> scheduler.io.out
  delta.io.in <> collector.io.out

  private val bodyOut = Wire(Decoupled(new ByteBeat(1)))
  if (useDirectSerializer) {
    val directSerializer = Module(
      new BlockDeltaPackOffsetBlockSerializer(
        sampleBits, maxBlockSize, omitAnchorLane))
    directSerializer.io.in <> delta.io.out
    bodyOut.valid := directSerializer.io.out.valid
    bodyOut.bits := directSerializer.io.out.bits
    directSerializer.io.out.ready := bodyOut.ready
  } else {
    val packer = Module(new FixedWidthBlockPacker(codeBits, maxBlockSize))
    val packedStage = Module(new ElasticBuffer(
      new PackedBlock(maxBlockSize, codeBits), entries = 1))
    val serializer = Module(
      new BlockDeltaPackBlockSerializer(sampleBits, maxBlockSize))
    packer.io.in <> delta.io.out
    packedStage.io.in <> packer.io.out
    serializer.io.in <> packedStage.io.out
    bodyOut.valid := serializer.io.out.valid
    bodyOut.bits := serializer.io.out.bits
    serializer.io.out.ready := bodyOut.ready
  }
  io.out <> bytePack.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg = Reg(new BlockDeltaPackCodecConfig(maxBlockSize))
  val headerCfgPendingReg = RegInit(false.B)
  val blockCfgPendingReg = RegInit(false.B)
  val headerPhaseReg = RegInit(false.B)
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputItemsReg = RegInit(0.U(64.W))
  val outputBytesReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !headerCfgPendingReg && !blockCfgPendingReg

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

  scheduler.io.in.valid := activeReg && !blockCfgPendingReg && io.in.valid
  scheduler.io.in.bits := io.in.bits
  io.in.ready := activeReg && !blockCfgPendingReg && scheduler.io.in.ready

  bytePack.io.in.valid := Mux(
    headerPhaseReg, header.io.out.valid, bodyOut.valid)
  bytePack.io.in.bits := Mux(
    headerPhaseReg, header.io.out.bits, bodyOut.bits)
  header.io.out.ready := headerPhaseReg && bytePack.io.in.ready
  bodyOut.ready := !headerPhaseReg && bytePack.io.in.ready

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
      io.cfg.bits.frame.signedData === signedData.B &&
      io.cfg.bits.blockSize >= 1.U &&
      io.cfg.bits.blockSize <= maxBlockSize.U

    configReg := io.cfg.bits
    expectedItemsReg := io.cfg.bits.frame.sourceItemCount
    inputItemsReg := 0.U
    outputBytesReg := 0.U
    blockCountReg := 0.U

    when(supported) {
      activeReg := true.B
      headerCfgPendingReg := true.B
      blockCfgPendingReg := io.cfg.bits.frame.sourceItemCount =/= 0.U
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
      "BlockDeltaPackCompressor: exactly one sample is required per beat")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "BlockDeltaPackCompressor: frameStart must mark the first sample")
    assert(nextItems <= expectedItemsReg,
      "BlockDeltaPackCompressor: input exceeds the configured count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "BlockDeltaPackCompressor: frameEnd disagrees with source count")
    inputItemsReg := nextItems
  }

  when(delta.io.out.fire) {
    blockCountReg := blockCountReg + 1.U
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputItemsReg === expectedItemsReg,
        "BlockDeltaPackCompressor: output ended before all samples arrived")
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

object EmitBlockDeltaPackCompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockDeltaPackCompressor(
      sampleBits = 16, maxBlockSize = 64, outBytes = 4, signedData = false),
    Array("--target-dir", "build/block_delta_pack_compressor_uint16")
  )
}
/** Emits the representative exact signed-16 Block Delta Pack compressor. */
object EmitBlockDeltaPackCompressorSInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockDeltaPackCompressor(
      sampleBits = 16, maxBlockSize = 64, outBytes = 4, signedData = true),
    Array("--target-dir", "build/block_delta_pack_compressor_sint16")
  )
}
