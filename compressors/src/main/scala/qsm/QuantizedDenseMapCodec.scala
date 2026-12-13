/*
 * ReMoZ | qsm | QuantizedDenseMapCodec
 *
 * Complete dense-only `QSD1` compressor for the controlled QSM ablation.
 * - Definitions: QuantizedDenseMapSimpleIntCompressor,
 *   QuantizedDenseMapSimpleIntDecompressor,
 *   EmitQuantizedDenseMapSimpleIntCompressorUInt16.
 */

package modularhwcomp.pipelines.quantizedsparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{BytePacker, ByteUnpacker}
import modularhwcomp.blocking.{BlockCollector, BlockExpander, BlockScheduler}
import modularhwcomp.families.quantizedsparsemap.{QuantizedDenseMapBlockDecoder, QuantizedDenseMapBlockEncoder}
import modularhwcomp.formats.quantizedsparsemap.{QuantizedDenseMapBlockParser, QuantizedDenseMapBlockSerializer, QuantizedSparseMapHeaderParser, QuantizedSparseMapHeaderSerializer}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/**
  * Complete dense-only `QSD1` compressor for the controlled QSM ablation.
  *
  * The control shell, scalar blocking, zero-anchor quantizer, fixed-width
  * packing, physical byte interface, and accounting match production QSM1.
  * Only raw retention, sparse compaction, and adaptive mode selection are
  * removed, so routed differences can be attributed to those primitives.
  */
class QuantizedDenseMapSimpleIntCompressor(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val outBytes: Int = 4,
    val parallelLanes: Int = 8,
    val moduleId: Int = 702
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(outBytes >= 1)
  require(parallelLanes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val maximumError =
    (((BigInt(1) << sampleBits) - 1) / 2).U(32.W)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new QuantizedSparseMapCodecConfig(maxBlockSize)
    ))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val header = Module(new QuantizedSparseMapHeaderSerializer(
    sampleBits, maxBlockSize, "QSD1"
  ))
  private val scheduler = Module(new BlockScheduler(sampleBits, maxBlockSize))
  private val collector = Module(new BlockCollector(sampleBits, maxBlockSize))
  private val encoder = Module(new QuantizedDenseMapBlockEncoder(
    sampleBits, maxBlockSize, parallelLanes
  ))
  private val serializer = Module(new QuantizedDenseMapBlockSerializer(
    sampleBits, maxBlockSize
  ))
  private val bytePack = Module(new BytePacker(outBytes))

  collector.io.in <> scheduler.io.out
  encoder.io.in <> collector.io.out
  serializer.io.in <> encoder.io.out
  io.out <> bytePack.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg = Reg(new QuantizedSparseMapCodecConfig(maxBlockSize))
  val headerCfgPendingReg = RegInit(false.B)
  val schedulerCfgPendingReg = RegInit(false.B)
  val encoderCfgPendingReg = RegInit(false.B)
  val headerPhaseReg = RegInit(false.B)
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputItemsReg = RegInit(0.U(64.W))
  val outputBytesReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !headerCfgPendingReg && !schedulerCfgPendingReg && !encoderCfgPendingReg

  header.io.cfg.valid := headerCfgPendingReg
  header.io.cfg.bits := configReg
  when(header.io.cfg.fire) { headerCfgPendingReg := false.B }

  scheduler.io.cfg.valid := schedulerCfgPendingReg
  scheduler.io.cfg.bits.frameId := configReg.frame.frameId
  scheduler.io.cfg.bits.blockSize := configReg.blockSize
  when(scheduler.io.cfg.fire) { schedulerCfgPendingReg := false.B }

  encoder.io.cfg.valid := encoderCfgPendingReg
  encoder.io.cfg.bits.frameId := configReg.frame.frameId
  encoder.io.cfg.bits.errorBound := configReg.errorBound
  when(encoder.io.cfg.fire) { encoderCfgPendingReg := false.B }

  val blocksConfigured = !schedulerCfgPendingReg && !encoderCfgPendingReg
  scheduler.io.in.valid := activeReg && blocksConfigured && io.in.valid
  scheduler.io.in.bits := io.in.bits
  io.in.ready := activeReg && blocksConfigured && scheduler.io.in.ready

  bytePack.io.in.valid := Mux(
    headerPhaseReg, header.io.out.valid, serializer.io.out.valid
  )
  bytePack.io.in.bits := Mux(
    headerPhaseReg, header.io.out.bits, serializer.io.out.bits
  )
  header.io.out.ready := headerPhaseReg && bytePack.io.in.ready
  serializer.io.out.ready := !headerPhaseReg && bytePack.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.frame.inputCountKnown &&
      io.cfg.bits.frame.sourceCountKnown &&
      io.cfg.bits.frame.inputItemCount ===
        io.cfg.bits.frame.sourceItemCount &&
      io.cfg.bits.frame.elementBits === sampleBits.U &&
      !io.cfg.bits.frame.signedData &&
      io.cfg.bits.blockSize >= 1.U &&
      io.cfg.bits.blockSize <= maxBlockSize.U &&
      io.cfg.bits.errorBound >= 1.U &&
      io.cfg.bits.errorBound <= maximumError

    configReg := io.cfg.bits
    expectedItemsReg := io.cfg.bits.frame.sourceItemCount
    inputItemsReg := 0.U
    outputBytesReg := 0.U
    blockCountReg := 0.U

    when(supported) {
      val nonempty = io.cfg.bits.frame.sourceItemCount =/= 0.U
      activeReg := true.B
      headerCfgPendingReg := true.B
      schedulerCfgPendingReg := nonempty
      encoderCfgPendingReg := nonempty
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
    assert(io.in.bits.nSamples === 1.U,
      "QSD1 compressor: exactly one sample is required per beat")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "QSD1 compressor: frameStart must mark the first sample")
    assert(nextItems <= expectedItemsReg,
      "QSD1 compressor: input exceeds the configured source count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "QSD1 compressor: frameEnd disagrees with source count")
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
        "QSD1 compressor: output ended before all source samples arrived")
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

/** Strict validating inverse of [[QuantizedDenseMapSimpleIntCompressor]]. */
class QuantizedDenseMapSimpleIntDecompressor(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val inBytes: Int = 4,
    val parallelLanes: Int = 4,
    val moduleId: Int = 703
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
    Module(new QuantizedSparseMapHeaderParser(
      sampleBits, maxBlockSize, "QSD1"
    ))
  }
  private val parser = withReset(childReset) {
    Module(new QuantizedDenseMapBlockParser(sampleBits, maxBlockSize))
  }
  private val decoder = withReset(childReset) {
    Module(new QuantizedDenseMapBlockDecoder(
      sampleBits, maxBlockSize, parallelLanes
    ))
  }
  private val expander = withReset(childReset) {
    Module(new BlockExpander(sampleBits, maxBlockSize))
  }

  decoder.io.in <> parser.io.out
  expander.io.in <> decoder.io.out
  io.out <> expander.io.out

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
      "QSD1 decompressor: invalid physical byte count")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "QSD1 decompressor: frameStart must mark the first byte")
    when(inputCountKnownReg) {
      assert(nextBytes <= expectedBytesReg,
        "QSD1 decompressor: compressed input exceeds its command")
      when(io.in.bits.frameEnd) {
        assert(nextBytes === expectedBytesReg,
          "QSD1 decompressor: final byte length differs from command")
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

  when(activeReg && (header.io.error.valid || parser.io.error.valid)) {
    pipelineResetReg := true.B
    activeReg := false.B
    resultReg.frameId := frameIdReg
    resultReg.status := Mux(
      header.io.error.valid, header.io.error.bits, parser.io.error.bits
    )
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg
    resultReg.outputItems(0) := outputItemsReg
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := blockCountReg
    resultValidReg := true.B
  }
}

object EmitQuantizedDenseMapSimpleIntCompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedDenseMapSimpleIntCompressor(16, 64, 4, 8),
    Array("--target-dir", "build/qsd_simple_int_compressor_uint16")
  )
}

object EmitQuantizedDenseMapSimpleIntDecompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedDenseMapSimpleIntDecompressor(16, 64, 4, 4),
    Array("--target-dir", "build/qsd_simple_int_decompressor_uint16")
  )
}
