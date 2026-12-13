/*
 * ReMoZ | bdp | BlockDeltaPackDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.blockdeltapack

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ByteUnpacker
import modularhwcomp.blocking.BlockExpander
import modularhwcomp.coding.{BlockDeltaZigZagDecoder, SerialFixedWidthBlockUnpacker}
import modularhwcomp.formats.blockdeltapack.{
  BlockDeltaPackBlockParser,
  BlockDeltaPackHeaderParser
}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/**
  * Validating exact inverse of [[BlockDeltaPackCompressor]].
  *
  * The header and every block record are checked before samples are exposed.
  * Packed fixed-width codes are unpacked serially, adjacent deltas are rebuilt
  * from each block anchor, and blocks are expanded into the scalar stream. The
  * independently anchored blocks contain all state needed for random block
  * restart; malformed metadata, padding, delta overflow, and length mismatch
  * become terminal status rather than partially successful frames.
  */
class BlockDeltaPackDecompressor(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val inBytes: Int = 4,
    val signedData: Boolean = false,
    val formatMagic: String = "BDP1",
    val omitAnchorLane: Boolean = false,
    val moduleId: Int = 621
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(formatMagic.length == 4)
  require(inBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val codeBits = sampleBits + 1

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  // A terminal error clears every child so that the next command starts from
  // an unambiguous byte and block boundary.
  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val byteUnpack = withReset(childReset) {
    Module(new ByteUnpacker(inBytes))
  }
  private val parserByteStage = withReset(childReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 1))
  }
  private val header = withReset(childReset) {
    Module(new BlockDeltaPackHeaderParser(
      sampleBits, maxBlockSize, formatMagic))
  }
  private val parser = withReset(childReset) {
    Module(new BlockDeltaPackBlockParser(
      sampleBits, maxBlockSize, omitAnchorLane))
  }
  private val unpacker = withReset(childReset) {
    Module(new SerialFixedWidthBlockUnpacker(
      codeBits, maxBlockSize, leadingZeroLane = omitAnchorLane))
  }
  private val delta = withReset(childReset) {
    Module(new BlockDeltaZigZagDecoder(sampleBits, maxBlockSize, signedData))
  }
  private val expander = withReset(childReset) {
    Module(new BlockExpander(sampleBits, maxBlockSize))
  }

  unpacker.io.in <> parser.io.out
  delta.io.in <> unpacker.io.out
  expander.io.in <> delta.io.out
  io.out <> expander.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val commandSignedReg = RegInit(false.B)
  val bodyPhaseReg = RegInit(false.B)
  val parserCfgPendingReg = RegInit(false.B)
  val inputCountKnownReg = RegInit(false.B)
  val sourceCountKnownReg = RegInit(false.B)
  val expectedBytesReg = RegInit(0.U(64.W))
  val commandSourceReg = RegInit(0.U(64.W))
  val decodedBlockSizeReg = RegInit(0.U(log2Ceil(maxBlockSize + 1).W))
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputBytesReg = RegInit(0.U(64.W))
  val outputItemsReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg && !parserCfgPendingReg

  byteUnpack.io.in.valid := activeReg && io.in.valid
  byteUnpack.io.in.bits := io.in.bits
  io.in.ready := activeReg && byteUnpack.io.in.ready
  parserByteStage.io.in <> byteUnpack.io.out

  header.io.in.valid := activeReg && !bodyPhaseReg && parserByteStage.io.out.valid
  header.io.in.bits := parserByteStage.io.out.bits
  parser.io.in.valid := activeReg && bodyPhaseReg && !parserCfgPendingReg &&
    parserByteStage.io.out.valid
  parser.io.in.bits := parserByteStage.io.out.bits
  parserByteStage.io.out.ready := Mux(
    bodyPhaseReg,
    !parserCfgPendingReg && parser.io.in.ready,
    header.io.in.ready
  )
  header.io.out.ready := activeReg

  parser.io.cfg.valid := parserCfgPendingReg
  parser.io.cfg.bits.frameId := frameIdReg
  parser.io.cfg.bits.blockSize := decodedBlockSizeReg
  when(parser.io.cfg.fire) {
    parserCfgPendingReg := false.B
  }

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.elementBits === sampleBits.U &&
      io.cfg.bits.signedData === signedData.B &&
      (!io.cfg.bits.inputCountKnown || io.cfg.bits.inputItemCount >= 16.U)

    frameIdReg := io.cfg.bits.frameId
    commandSignedReg := io.cfg.bits.signedData
    inputCountKnownReg := io.cfg.bits.inputCountKnown
    sourceCountKnownReg := io.cfg.bits.sourceCountKnown
    expectedBytesReg := io.cfg.bits.inputItemCount
    commandSourceReg := io.cfg.bits.sourceItemCount
    expectedItemsReg := 0.U
    inputBytesReg := 0.U
    outputItemsReg := 0.U
    blockCountReg := 0.U
    bodyPhaseReg := false.B
    parserCfgPendingReg := false.B

    when(supported) {
      activeReg := true.B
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
    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U,
      "BlockDeltaPackDecompressor: invalid physical byte count")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "BlockDeltaPackDecompressor: frameStart must mark the first byte")
    when(inputCountKnownReg) {
      assert(nextBytes <= expectedBytesReg,
        "BlockDeltaPackDecompressor: compressed input exceeds its command")
      when(io.in.bits.frameEnd) {
        assert(nextBytes === expectedBytesReg,
          "BlockDeltaPackDecompressor: final byte length differs from command")
      }
    }
    inputBytesReg := nextBytes
  }

  when(header.io.out.fire) {
    val sourceMismatch = sourceCountKnownReg &&
      commandSourceReg =/= header.io.out.bits.sourceItemCount
    val signedMismatch = commandSignedReg =/= header.io.out.bits.signedData

    when(sourceMismatch || signedMismatch) {
      pipelineResetReg := true.B
      activeReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := Mux(
        sourceMismatch,
        StreamStatus.LengthMismatch,
        StreamStatus.UnsupportedConfig
      )
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.otherwise {
      expectedItemsReg := header.io.out.bits.sourceItemCount
      decodedBlockSizeReg := header.io.out.bits.blockSize
      when(header.io.out.bits.sourceItemCount === 0.U) {
        activeReg := false.B
        resultReg.frameId := frameIdReg
        resultReg.status := StreamStatus.Success
        resultReg.sourceId := moduleId.U
        resultReg.inputItems := inputBytesReg
        resultReg.outputItems(0) := 0.U
        resultReg.outputBytes(0) := 0.U
        resultReg.blockCount := 0.U
        resultValidReg := true.B
      }.otherwise {
        bodyPhaseReg := true.B
        parserCfgPendingReg := true.B
      }
    }
  }

  when(parser.io.out.fire) {
    blockCountReg := blockCountReg + 1.U
  }

  when(io.out.fire) {
    val nextItems = outputItemsReg + 1.U
    val lengthFailure = nextItems > expectedItemsReg ||
      (nextItems === expectedItemsReg && !io.out.bits.frameEnd) ||
      (io.out.bits.frameEnd && nextItems =/= expectedItemsReg)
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

  when(activeReg && (header.io.error.valid || parser.io.error.valid ||
      delta.io.error.valid)) {
    pipelineResetReg := true.B
    activeReg := false.B
    resultReg.frameId := frameIdReg
    resultReg.status := Mux(
      header.io.error.valid,
      header.io.error.bits,
      Mux(parser.io.error.valid, parser.io.error.bits, delta.io.error.bits)
    )
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg
    resultReg.outputItems(0) := outputItemsReg
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := blockCountReg
    resultValidReg := true.B
  }
}

object EmitBlockDeltaPackDecompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockDeltaPackDecompressor(
      sampleBits = 16, maxBlockSize = 64, inBytes = 4, signedData = false),
    Array("--target-dir", "build/block_delta_pack_decompressor_uint16")
  )
}
/** Emits the representative exact signed-16 Block Delta Pack inverse. */
object EmitBlockDeltaPackDecompressorSInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockDeltaPackDecompressor(
      sampleBits = 16, maxBlockSize = 64, inBytes = 4, signedData = true),
    Array("--target-dir", "build/block_delta_pack_decompressor_sint16")
  )
}
