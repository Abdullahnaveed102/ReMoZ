/*
 * ReMoZ | qsm | QuantizedSparseMapSimpleIntDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.quantizedsparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ByteUnpacker
import modularhwcomp.blocking.BlockExpander
import modularhwcomp.families.quantizedsparsemap.QuantizedSparseMapBlockDecoder
import modularhwcomp.formats.quantizedsparsemap.{QuantizedSparseMapBlockParser, QuantizedSparseMapHeaderParser}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/** Strict validating inverse of [[QuantizedSparseMapSimpleIntCompressor]]. */
class QuantizedSparseMapSimpleIntDecompressor(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val inBytes: Int = 4,
    val parallelLanes: Int = 8,
    val moduleId: Int = 701
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(inBytes >= 1)
  require(parallelLanes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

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
    Module(new QuantizedSparseMapHeaderParser(sampleBits, maxBlockSize))
  }
  private val parser = withReset(childReset) {
    Module(new QuantizedSparseMapBlockParser(sampleBits, maxBlockSize))
  }
  private val decoder = withReset(childReset) {
    Module(new QuantizedSparseMapBlockDecoder(
      sampleBits, maxBlockSize, parallelLanes
    ))
  }
  private val expander = withReset(childReset) {
    Module(new BlockExpander(sampleBits, maxBlockSize))
  }

  decoder.io.in <> parser.io.out
  expander.io.in <> decoder.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val commandSignedReg = RegInit(false.B)
  val bodyPhaseReg = RegInit(false.B)
  val parserCfgPendingReg = RegInit(false.B)
  val decoderCfgPendingReg = RegInit(false.B)
  val inputCountKnownReg = RegInit(false.B)
  val sourceCountKnownReg = RegInit(false.B)
  val expectedBytesReg = RegInit(0.U(64.W))
  val commandSourceReg = RegInit(0.U(64.W))
  val decodedBlockSizeReg = RegInit(0.U(log2Ceil(maxBlockSize + 1).W))
  val decodedErrorBoundReg = RegInit(1.U(32.W))
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputBytesReg = RegInit(0.U(64.W))
  val outputItemsReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.out.valid := activeReg && expander.io.out.valid
  io.out.bits := expander.io.out.bits
  expander.io.out.ready := activeReg && io.out.ready

  io.cfg.ready := !activeReg && !resultValidReg &&
    !parserCfgPendingReg && !decoderCfgPendingReg

  byteUnpack.io.in.valid := activeReg && io.in.valid
  byteUnpack.io.in.bits := io.in.bits
  io.in.ready := activeReg && byteUnpack.io.in.ready
  parserByteStage.io.in <> byteUnpack.io.out

  header.io.in.valid := activeReg && !bodyPhaseReg &&
    parserByteStage.io.out.valid
  header.io.in.bits := parserByteStage.io.out.bits
  parser.io.in.valid := activeReg && bodyPhaseReg &&
    !parserCfgPendingReg && parserByteStage.io.out.valid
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
  parser.io.cfg.bits.errorBound := decodedErrorBoundReg
  parser.io.cfg.bits.sourceItemCount := expectedItemsReg
  when(parser.io.cfg.fire) { parserCfgPendingReg := false.B }

  decoder.io.cfg.valid := decoderCfgPendingReg
  decoder.io.cfg.bits.frameId := frameIdReg
  decoder.io.cfg.bits.errorBound := decodedErrorBoundReg
  when(decoder.io.cfg.fire) { decoderCfgPendingReg := false.B }

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.elementBits === sampleBits.U &&
      !io.cfg.bits.signedData &&
      (!io.cfg.bits.inputCountKnown || io.cfg.bits.inputItemCount >= 20.U)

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
    decoderCfgPendingReg := false.B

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
      "QSM1 decompressor: invalid physical byte count")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "QSM1 decompressor: frameStart must mark the first byte")
    when(inputCountKnownReg) {
      assert(nextBytes <= expectedBytesReg,
        "QSM1 decompressor: compressed input exceeds its command")
      when(io.in.bits.frameEnd) {
        assert(nextBytes === expectedBytesReg,
          "QSM1 decompressor: final byte length differs from command")
      }
    }
    inputBytesReg := nextBytes
  }

  when(header.io.out.fire) {
    val sourceMismatch = sourceCountKnownReg &&
      commandSourceReg =/= header.io.out.bits.sourceItemCount

    when(sourceMismatch || commandSignedReg) {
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
      decodedErrorBoundReg := header.io.out.bits.errorBound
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
        decoderCfgPendingReg := true.B
      }
    }
  }

  when(parser.io.out.fire) { blockCountReg := blockCountReg + 1.U }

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

  // A child can hold its error until next cycle's reset. Capture exactly once,
  // including any concurrent transfers, then hold the terminal report unchanged.
  when(activeReg && (header.io.error.valid || parser.io.error.valid)) {
    pipelineResetReg := true.B
    activeReg := false.B
    resultReg.frameId := frameIdReg
    resultReg.status := Mux(
      header.io.error.valid, header.io.error.bits, parser.io.error.bits
    )
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg + Mux(io.in.fire, io.in.bits.nBytes, 0.U)
    resultReg.outputItems(0) := outputItemsReg + io.out.fire.asUInt
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := blockCountReg + parser.io.out.fire.asUInt
    resultValidReg := true.B
  }
}

object EmitQuantizedSparseMapSimpleIntDecompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapSimpleIntDecompressor(16, 64, 4, 4),
    Array("--target-dir", "build/qsm_simple_int_decompressor_uint16")
  )
}

/** Emits the selected four-lane production inverse for retained route evidence. */
object EmitQuantizedSparseMapSimpleIntDecompressorUInt16Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapSimpleIntDecompressor(16, 64, 4, 4),
    Array("--target-dir", "build/qsm_simple_int_decompressor_uint16_lanes4")
  )
}

/** Emits a two-lane inverse candidate for the QSM1 DSP/latency sweep. */
object EmitQuantizedSparseMapSimpleIntDecompressorUInt16Lanes2 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapSimpleIntDecompressor(16, 64, 4, 2),
    Array("--target-dir", "build/qsm_simple_int_decompressor_uint16_lanes2")
  )
}

/** Emits a single-lane inverse candidate for minimum QSM1 multiplier area. */
object EmitQuantizedSparseMapSimpleIntDecompressorUInt16Lanes1 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapSimpleIntDecompressor(16, 64, 4, 1),
    Array("--target-dir", "build/qsm_simple_int_decompressor_uint16_lanes1")
  )
}
