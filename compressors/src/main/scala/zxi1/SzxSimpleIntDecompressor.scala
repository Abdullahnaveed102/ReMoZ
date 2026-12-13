/*
 * ReMoZ | zxi1 | SzxSimpleIntDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ByteUnpacker
import modularhwcomp.blocking.BlockExpander
import modularhwcomp.coding.SerialFixedWidthBlockUnpacker
import modularhwcomp.formats.szx.{SzxBlockParser, SzxHeaderParser}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._
import modularhwcomp.quantization.BankedBlockStepDequantizer

/**
  * Reference-compatible inverse of `SzxSimpleIntCompressor`.
  *
  * The header is validated before block parsing begins. Parsed fixed-width
  * indices are unpacked, dequantized from their base and header step, clamped
  * to the unsigned element format, and expanded to scalar samples. Header,
  * record, length, and source-count failures produce terminal status.
  */
class SzxSimpleIntDecompressor(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val inBytes: Int = 4,
    val moduleId: Int = 201
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits),
    "SzxSimpleIntDecompressor supports integer widths 8, 16, and 32")
  require(maxBlockSize >= 1, "SzxSimpleIntDecompressor maxBlockSize must be positive")
  require(inBytes >= 1, "SzxSimpleIntDecompressor inBytes must be positive")
  require(moduleId >= 0 && moduleId < (1 << 16), "moduleId must fit in 16 bits")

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
  private val parserByteStage = withReset(childReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 1))
  }
  private val header     = withReset(childReset) {
    Module(new SzxHeaderParser(sampleBits, maxBlockSize))
  }
  private val parser     = withReset(childReset) {
    Module(new SzxBlockParser(sampleBits, maxBlockSize))
  }
  private val fixedUnpack = withReset(childReset) {
    Module(new SerialFixedWidthBlockUnpacker(sampleBits, maxBlockSize))
  }
  private val dequantizer = withReset(childReset) {
    Module(new BankedBlockStepDequantizer(sampleBits, maxBlockSize))
  }
  private val expander = withReset(childReset) {
    Module(new BlockExpander(sampleBits, maxBlockSize))
  }

  fixedUnpack.io.in <> parser.io.out
  dequantizer.io.in <> fixedUnpack.io.out
  expander.io.in <> dequantizer.io.out

  val activeReg           = RegInit(false.B)
  val resultValidReg      = RegInit(false.B)
  val frameIdReg          = RegInit(0.U(16.W))
  val bodyPhaseReg        = RegInit(false.B)
  val parserCfgPendingReg  = RegInit(false.B)
  val dequantCfgPendingReg = RegInit(false.B)
  val inputCountKnownReg  = RegInit(false.B)
  val sourceCountKnownReg = RegInit(false.B)
  val expectedBytesReg    = RegInit(0.U(64.W))
  val commandSourceReg    = RegInit(0.U(64.W))
  val decodedBlockSizeReg = RegInit(0.U(log2Ceil(maxBlockSize + 1).W))
  val decodedQuantStepReg = RegInit(1.U(32.W))
  val expectedItemsReg    = RegInit(0.U(64.W))
  val inputBytesReg       = RegInit(0.U(64.W))
  val outputItemsReg      = RegInit(0.U(64.W))
  val blockCountReg       = RegInit(0.U(32.W))
  val resultReg           = Reg(new FrameResult(1))

  io.out.valid := activeReg && expander.io.out.valid
  io.out.bits := expander.io.out.bits
  expander.io.out.ready := activeReg && io.out.ready

  io.cfg.ready := !activeReg && !resultValidReg &&
    !parserCfgPendingReg && !dequantCfgPendingReg

  byteUnpack.io.in.valid := activeReg && io.in.valid
  byteUnpack.io.in.bits  := io.in.bits
  io.in.ready            := activeReg && byteUnpack.io.in.ready

  parserByteStage.io.in <> byteUnpack.io.out

  header.io.in.valid := activeReg && !bodyPhaseReg && parserByteStage.io.out.valid
  header.io.in.bits  := parserByteStage.io.out.bits
  val bodyConfigured = !parserCfgPendingReg && !dequantCfgPendingReg
  parser.io.in.valid := activeReg && bodyPhaseReg && bodyConfigured &&
    parserByteStage.io.out.valid
  parser.io.in.bits := parserByteStage.io.out.bits
  parserByteStage.io.out.ready := Mux(
    bodyPhaseReg,
    bodyConfigured && parser.io.in.ready,
    header.io.in.ready
  )

  header.io.out.ready := activeReg
  parser.io.cfg.valid := parserCfgPendingReg
  parser.io.cfg.bits.frameId   := frameIdReg
  parser.io.cfg.bits.blockSize := decodedBlockSizeReg
  when(parser.io.cfg.fire) {
    parserCfgPendingReg := false.B
  }

  dequantizer.io.cfg.valid          := dequantCfgPendingReg
  dequantizer.io.cfg.bits.frameId   := frameIdReg
  dequantizer.io.cfg.bits.quantStep := decodedQuantStepReg
  when(dequantizer.io.cfg.fire) {
    dequantCfgPendingReg := false.B
  }

  io.result.valid := resultValidReg
  io.result.bits  := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.elementBits === sampleBits.U && !io.cfg.bits.signedData &&
      (!io.cfg.bits.inputCountKnown || io.cfg.bits.inputItemCount >= 25.U)

    frameIdReg          := io.cfg.bits.frameId
    inputCountKnownReg  := io.cfg.bits.inputCountKnown
    sourceCountKnownReg := io.cfg.bits.sourceCountKnown
    expectedBytesReg    := io.cfg.bits.inputItemCount
    commandSourceReg    := io.cfg.bits.sourceItemCount
    expectedItemsReg    := 0.U
    inputBytesReg       := 0.U
    outputItemsReg      := 0.U
    blockCountReg       := 0.U
    bodyPhaseReg         := false.B
    parserCfgPendingReg  := false.B
    dequantCfgPendingReg := false.B

    when(supported) {
      activeReg := true.B
    }.otherwise {
      activeReg                 := false.B
      resultReg.frameId         := io.cfg.bits.frameId
      resultReg.status          := StreamStatus.UnsupportedConfig
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := 0.U
      resultReg.outputItems(0)  := 0.U
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := 0.U
      resultValidReg            := true.B
    }
  }

  when(io.in.fire) {
    val nextBytes = inputBytesReg + io.in.bits.nBytes
    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U,
      "SzxSimpleIntDecompressor: nBytes is outside the physical input width")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "SzxSimpleIntDecompressor: frameStart must mark exactly the first byte")
    when(inputCountKnownReg) {
      assert(nextBytes <= expectedBytesReg,
        "SzxSimpleIntDecompressor: compressed input exceeds its declared length")
      when(io.in.bits.frameEnd) {
        assert(nextBytes === expectedBytesReg,
          "SzxSimpleIntDecompressor: final compressed length differs from the command")
      }
    }
    inputBytesReg := nextBytes
  }

  when(header.io.out.fire) {
    val sourceMismatch = sourceCountKnownReg &&
      commandSourceReg =/= header.io.out.bits.sourceItemCount

    when(sourceMismatch) {
      pipelineResetReg          := true.B
      activeReg                 := false.B
      resultReg.frameId         := frameIdReg
      resultReg.status          := StreamStatus.LengthMismatch
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputBytesReg
      resultReg.outputItems(0)  := 0.U
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := 0.U
      resultValidReg            := true.B
    }.otherwise {
      expectedItemsReg := header.io.out.bits.sourceItemCount
      decodedBlockSizeReg := header.io.out.bits.blockSize
      decodedQuantStepReg := header.io.out.bits.quantStep
      when(header.io.out.bits.sourceItemCount === 0.U) {
        activeReg                 := false.B
        resultReg.frameId         := frameIdReg
        resultReg.status          := StreamStatus.Success
        resultReg.sourceId        := moduleId.U
        resultReg.inputItems      := inputBytesReg
        resultReg.outputItems(0)  := 0.U
        resultReg.outputBytes(0)  := 0.U
        resultReg.blockCount      := 0.U
        resultValidReg            := true.B
      }.otherwise {
        bodyPhaseReg         := true.B
        parserCfgPendingReg  := true.B
        dequantCfgPendingReg := true.B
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
      pipelineResetReg          := true.B
      activeReg                 := false.B
      resultReg.frameId         := frameIdReg
      resultReg.status          := StreamStatus.LengthMismatch
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputBytesReg
      resultReg.outputItems(0)  := nextItems
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := blockCountReg
      resultValidReg            := true.B
    }.elsewhen(io.out.bits.frameEnd) {
      activeReg                 := false.B
      resultReg.frameId         := frameIdReg
      resultReg.status          := StreamStatus.Success
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputBytesReg
      resultReg.outputItems(0)  := nextItems
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := blockCountReg
      resultValidReg            := true.B
    }
  }

  // A child can hold its error until next cycle's reset. Capture exactly once,
  // including any concurrent transfers, then hold the terminal report unchanged.
  when(activeReg && (header.io.error.valid || parser.io.error.valid)) {
    pipelineResetReg          := true.B
    activeReg                 := false.B
    resultReg.frameId         := frameIdReg
    resultReg.status := Mux(
      header.io.error.valid,
      header.io.error.bits,
      parser.io.error.bits
    )
    resultReg.sourceId        := moduleId.U
    resultReg.inputItems      := inputBytesReg + Mux(io.in.fire, io.in.bits.nBytes, 0.U)
    resultReg.outputItems(0)  := outputItemsReg + io.out.fire.asUInt
    resultReg.outputBytes(0)  := 0.U
    resultReg.blockCount      := blockCountReg + parser.io.out.fire.asUInt
    resultValidReg            := true.B
  }
}

/** Emits the reference-compatible SZx simple integer inverse for RTL inspection. */
object EmitSzxSimpleIntDecompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxSimpleIntDecompressor(sampleBits = 32, maxBlockSize = 64, inBytes = 4),
    Array("--target-dir", "build/szx_simple_int_decompressor")
  )
}

/** Emits the production UInt16 SZx inverse used for dataset characterization. */
object EmitSzxSimpleIntDecompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxSimpleIntDecompressor(sampleBits = 16, maxBlockSize = 64, inBytes = 4),
    Array("--target-dir", "build/szx_simple_int_decompressor_uint16")
  )
}
/** Emits the representative UInt8 numeric SZx inverse profile. */
object EmitSzxSimpleIntDecompressorUInt8 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxSimpleIntDecompressor(
      sampleBits = 8, maxBlockSize = 64, inBytes = 4),
    Array("--target-dir", "build/szx_simple_int_decompressor_uint8")
  )
}
