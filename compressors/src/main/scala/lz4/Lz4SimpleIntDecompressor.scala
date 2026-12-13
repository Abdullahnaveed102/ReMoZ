/*
 * ReMoZ | lz4 | Lz4SimpleIntDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{ByteUnpacker, ScalarFormatLittleEndian}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.formats.lz4._
import modularhwcomp.families.lz.LzHistoryReplay
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/**
  * Bounded inverse of the reference-compatible `LZ4_simple_INT` compressor.
  *
  * Container validation and overlapping history replay remain separate stages.
  * The baseline keeps distinct sequence parsing/expansion; the selectable
  * timing recipe fuses those internal stages into validated narrow LZ tokens.
  * Both paths supply the same replay tokens. History handling is shared
  * with Snappy and does not depend on the LZ4 parsing schedule.
  */
class Lz4SimpleIntDecompressor(
    val maxFrameBytes: Int = 64,
    val tokenLiteralBytes: Int = 8,
    val inBytes: Int = 4,
    val moduleId: Int = 521,
    val useBlockRamHistory: Boolean = false,
    val registerParserInput: Boolean = false,
    val stageSequenceValidation: Boolean = false,
    val useDirectTokenParser: Boolean = false,
    val useBlockRamContainerStorage: Boolean = false,
    val useBlockRamFormatStorage: Boolean = false,
    val sourceFormat: Option[ScalarFormat] = None,
    val enableFormatReadPrefetch: Boolean = true,
    val forwardFormatRamResponse: Boolean = false,
    val overlapContainerRamReplay: Boolean = false
) extends Module {
  require(maxFrameBytes >= 4 && isPow2(maxFrameBytes))
  require(!forwardFormatRamResponse || (useDirectTokenParser && useBlockRamFormatStorage),
    "format response forwarding requires the RAM-backed direct parser")
  require(!useBlockRamFormatStorage || useDirectTokenParser,
    "RAM-backed format storage requires the direct token parser")
  require(tokenLiteralBytes >= 1 && tokenLiteralBytes <= maxFrameBytes)
  require(inBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  // Binding a scalar format constrains only the stored-width metadata carried
  // by the LZ4 envelope; decoding remains an exact raw-byte operation.
  private val sourceStorageBits =
    sourceFormat.map(ScalarFormatLittleEndian.requireSupported)

  private val maxPayloadBytes =
    maxFrameBytes + maxFrameBytes / 255 + 32

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out    = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  val byteUnpacker = withReset(childReset) { Module(new ByteUnpacker(inBytes)) }
  val containerReader = withReset(childReset) {
    Module(new Lz4ContainerReader(
      maxPayloadBytes, maxFrameBytes, useBlockRamContainerStorage, overlapContainerRamReplay))
  }
  val formatInput = Wire(Decoupled(new ByteBeat(1)))
  val formatTokens = Wire(Decoupled(new LzToken(tokenLiteralBytes)))
  val formatCfg = Wire(Decoupled(new FrameCommand))
  val formatError = Wire(Valid(StreamStatus()))
  val formatComplete = Wire(Bool())

  if (useDirectTokenParser) {
    val directParser = withReset(childReset) {
      Module(new Lz4BlockTokenParser(
        maxPayloadBytes, maxFrameBytes, tokenLiteralBytes,
        useBlockRamFormatStorage, enableFormatReadPrefetch, forwardFormatRamResponse))
    }
    directParser.io.in <> formatInput
    formatTokens <> directParser.io.out
    formatCfg.ready := true.B
    formatError.valid := directParser.io.error.valid
    formatError.bits := directParser.io.error.bits
    formatComplete := directParser.io.done
  } else {
    val blockParser = withReset(childReset) {
      Module(new Lz4BlockParser(
        maxFrameBytes, maxPayloadBytes, maxFrameBytes))
    }
    val sequenceExpander = withReset(childReset) {
      Module(new Lz4SequenceTokenExpander(
        maxFrameBytes, tokenLiteralBytes, stageSequenceValidation))
    }
    blockParser.io.in <> formatInput
    sequenceExpander.io.in <> blockParser.io.out
    formatTokens <> sequenceExpander.io.out
    sequenceExpander.io.cfg <> formatCfg
    formatError.valid :=
      blockParser.io.error.valid || sequenceExpander.io.error.valid
    formatError.bits := Mux(
      blockParser.io.error.valid,
      blockParser.io.error.bits,
      sequenceExpander.io.error.bits)
    formatComplete := blockParser.io.out.fire &&
      blockParser.io.out.bits.frameEnd
  }

  val history = withReset(childReset) {
    Module(new LzHistoryReplay(
      tokenLiteralBytes, maxFrameBytes, moduleId = moduleId,
      useBlockRamHistory = useBlockRamHistory
    ))
  }

  byteUnpacker.io.out <> containerReader.io.in
  history.io.in <> formatTokens
  io.out <> history.io.out

  val activeReg             = RegInit(false.B)
  val resultValidReg        = RegInit(false.B)
  val commandReg            = Reg(new FrameCommand)
  val expanderCfgPendingReg = RegInit(false.B)
  val historyCfgPendingReg  = RegInit(false.B)
  val decodedHeaderReg      = Reg(new Lz4DecodedHeader)
  val inputBytesReg         = RegInit(0.U(64.W))
  val outputBytesReg        = RegInit(0.U(64.W))
  val parserDoneReg         = RegInit(false.B)
  val historyDoneReg        = RegInit(false.B)
  val resultReg             = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !expanderCfgPendingReg && !historyCfgPendingReg

  byteUnpacker.io.in.valid := activeReg && io.in.valid
  byteUnpacker.io.in.bits  := io.in.bits
  io.in.ready              := activeReg && byteUnpacker.io.in.ready

  containerReader.io.header.ready := activeReg &&
    !expanderCfgPendingReg && !historyCfgPendingReg

  formatCfg.valid := expanderCfgPendingReg
  formatCfg.bits.contractVersion := ProtocolVersion.current.U
  formatCfg.bits.frameId := commandReg.frameId
  formatCfg.bits.inputCountKnown := false.B
  formatCfg.bits.inputItemCount := 0.U
  formatCfg.bits.sourceCountKnown := true.B
  formatCfg.bits.sourceItemCount := decodedHeaderReg.sourceBytes
  formatCfg.bits.elementBits := 8.U
  formatCfg.bits.signedData := false.B
  formatCfg.bits.flags := 0.U
  when(formatCfg.fire) {
    expanderCfgPendingReg := false.B
  }

  history.io.cfg.valid := historyCfgPendingReg
  history.io.cfg.bits.contractVersion := ProtocolVersion.current.U
  history.io.cfg.bits.frameId := commandReg.frameId
  history.io.cfg.bits.inputCountKnown := false.B
  history.io.cfg.bits.inputItemCount := 0.U
  history.io.cfg.bits.sourceCountKnown := true.B
  history.io.cfg.bits.sourceItemCount := decodedHeaderReg.sourceBytes
  history.io.cfg.bits.elementBits := 8.U
  history.io.cfg.bits.signedData := false.B
  history.io.cfg.bits.flags := 0.U
  when(history.io.cfg.fire) {
    historyCfgPendingReg := false.B
  }

  val bodyConfigured =
    !expanderCfgPendingReg && !historyCfgPendingReg
  // The optional non-flowing queue is a physical timing choice only. It cuts
  // the container-reader/parser ready and payload-index paths while retaining
  // the exact byte stream, framing markers, and malformed-input behavior.
  if (registerParserInput) {
    val parserInputBuffer = withReset(childReset) {
      Module(new ElasticBuffer(new ByteBeat(1), entries = 1))
    }
    parserInputBuffer.io.in.valid := activeReg && bodyConfigured &&
      containerReader.io.out.valid
    parserInputBuffer.io.in.bits := containerReader.io.out.bits
    containerReader.io.out.ready := activeReg && bodyConfigured &&
      parserInputBuffer.io.in.ready
    formatInput <> parserInputBuffer.io.out
  } else {
    formatInput.valid := activeReg && bodyConfigured &&
      containerReader.io.out.valid
    formatInput.bits := containerReader.io.out.bits
    containerReader.io.out.ready := activeReg && bodyConfigured &&
      formatInput.ready
  }

  history.io.result.ready := true.B

  io.result.valid := resultValidReg
  io.result.bits  := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val widthSupported = io.cfg.bits.elementBits === 8.U ||
      io.cfg.bits.elementBits === 16.U ||
      io.cfg.bits.elementBits === 32.U
    val sourceWidthMatches = sourceStorageBits match {
      case Some(bits) => io.cfg.bits.elementBits === bits.U
      case None       => true.B
    }
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      widthSupported && sourceWidthMatches && !io.cfg.bits.signedData &&
      (!io.cfg.bits.inputCountKnown ||
        io.cfg.bits.inputItemCount >= 25.U) &&
      (!io.cfg.bits.sourceCountKnown ||
        io.cfg.bits.sourceItemCount <= maxFrameBytes.U)

    commandReg            := io.cfg.bits
    inputBytesReg         := 0.U
    outputBytesReg        := 0.U
    parserDoneReg         := false.B
    historyDoneReg        := false.B
    expanderCfgPendingReg := false.B
    historyCfgPendingReg  := false.B

    when(supported) {
      activeReg := true.B
    }.otherwise {
      activeReg                := false.B
      resultReg.frameId        := io.cfg.bits.frameId
      resultReg.status         := StreamStatus.UnsupportedConfig
      resultReg.sourceId       := moduleId.U
      resultReg.inputItems     := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount     := 0.U
      resultValidReg           := true.B
    }
  }

  when(io.in.fire) {
    val nextBytes = inputBytesReg + io.in.bits.nBytes
    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U,
      "Lz4SimpleIntDecompressor nBytes exceeds the physical input width")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "Lz4SimpleIntDecompressor frameStart must mark the first file byte")
    when(commandReg.inputCountKnown) {
      assert(nextBytes <= commandReg.inputItemCount,
        "Lz4SimpleIntDecompressor input exceeds configured file bytes")
      when(io.in.bits.frameEnd) {
        assert(nextBytes === commandReg.inputItemCount,
          "Lz4SimpleIntDecompressor final file length differs from command")
      }
    }
    inputBytesReg := nextBytes
  }

  when(containerReader.io.header.fire) {
    val widthMismatch =
      containerReader.io.header.bits.elementBits =/= commandReg.elementBits
    val sourceMismatch = commandReg.sourceCountKnown &&
      containerReader.io.header.bits.sourceBytes =/=
        commandReg.sourceItemCount

    decodedHeaderReg := containerReader.io.header.bits
    when(widthMismatch || sourceMismatch) {
      pipelineResetReg          := true.B
      activeReg                 := false.B
      resultReg.frameId         := commandReg.frameId
      resultReg.status          := StreamStatus.LengthMismatch
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputBytesReg
      resultReg.outputItems(0)  := 0.U
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := 0.U
      resultValidReg            := true.B
    }.otherwise {
      expanderCfgPendingReg := (!useDirectTokenParser).B
      historyCfgPendingReg  := true.B
    }
  }

  val parserCompletes = formatComplete
  when(parserCompletes) {
    parserDoneReg := true.B
  }

  when(io.out.fire) {
    outputBytesReg := outputBytesReg + 1.U
  }

  val historyCompletes = history.io.result.fire &&
    history.io.result.bits.status === StreamStatus.Success
  when(historyCompletes) {
    historyDoneReg := true.B
  }

  when(activeReg &&
      (parserDoneReg || parserCompletes) &&
      (historyDoneReg || historyCompletes)) {
    val finalOutputBytes = outputBytesReg +
      Mux(io.out.fire, 1.U, 0.U)
    activeReg                := false.B
    resultReg.frameId        := commandReg.frameId
    resultReg.status         := StreamStatus.Success
    resultReg.sourceId       := moduleId.U
    resultReg.inputItems     := inputBytesReg
    resultReg.outputItems(0) := finalOutputBytes
    resultReg.outputBytes(0) := finalOutputBytes
    resultReg.blockCount     := 1.U
    resultValidReg           := true.B
  }

  val readerError = containerReader.io.error.valid
  val parserError = formatError.valid
  val historyError = history.io.result.valid &&
    history.io.result.bits.status =/= StreamStatus.Success
  val anyError = readerError || parserError || historyError
  val errorStatus = Mux(readerError, containerReader.io.error.bits,
    Mux(parserError, formatError.bits, history.io.result.bits.status))

  when(anyError && activeReg) {
    pipelineResetReg          := true.B
    activeReg                 := false.B
    expanderCfgPendingReg     := false.B
    historyCfgPendingReg      := false.B
    resultReg.frameId         := commandReg.frameId
    resultReg.status          := errorStatus
    resultReg.sourceId        := moduleId.U
    resultReg.inputItems      := inputBytesReg
    resultReg.outputItems(0)  := outputBytesReg
    resultReg.outputBytes(0)  := outputBytesReg
    resultReg.blockCount      := 0.U
    resultValidReg            := true.B
  }

  // Preserve the constructor used by clients compiled before the opt-in alternative.
  def this(cap: Int, lanes: Int, bus: Int, id: Int, rh: Boolean, registered: Boolean,
      staged: Boolean, direct: Boolean, rc: Boolean, rf: Boolean,
      fmt: Option[ScalarFormat], prefetch: Boolean, fwd: Boolean) =
    this(cap, lanes, bus, id, rh, registered, staged, direct, rc, rf, fmt, prefetch, fwd, false)
  def this(cap: Int, lanes: Int, bus: Int, id: Int, rh: Boolean, registered: Boolean,
      staged: Boolean, direct: Boolean, rc: Boolean, rf: Boolean,
      fmt: Option[ScalarFormat], prefetch: Boolean) =
    this(cap, lanes, bus, id, rh, registered, staged, direct, rc, rf, fmt, prefetch, false)
}

object EmitLz4SimpleIntDecompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SimpleIntDecompressor(64, 8, 4),
    Array("--target-dir", "build/lz4_simple_int_decompressor")
  )
}

object EmitLz4SimpleIntDecompressorBlockRamHistory extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SimpleIntDecompressor(
      64, 8, 4, useBlockRamHistory = true),
    Array("--target-dir", "build/lz4_simple_int_decompressor_bram_history")
  )
}

object EmitLz4SimpleIntDecompressorRegisteredParserInput extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SimpleIntDecompressor(
      64, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true),
    Array("--target-dir",
      "build/lz4_simple_int_decompressor_registered_parser_input")
  )
}

object EmitLz4SimpleIntDecompressorStagedValidation extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SimpleIntDecompressor(
      64, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      stageSequenceValidation = true),
    Array("--target-dir",
      "build/lz4_simple_int_decompressor_staged_validation")
  )
}

object EmitLz4SimpleIntDecompressorDirectTokens extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SimpleIntDecompressor(
      64, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true),
    Array("--target-dir",
      "build/lz4_simple_int_decompressor_direct_tokens")
  )
}

object EmitLz4SimpleIntDecompressorRamStorage4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SimpleIntDecompressor(
      4096, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true,
      useBlockRamContainerStorage = true,
      useBlockRamFormatStorage = true),
    Array("--target-dir",
      "build/lz4_simple_int_decompressor_ram_storage_4096")
  )
}

object EmitLz4SimpleIntDecompressorRamStorage4096NoPrefetch extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SimpleIntDecompressor(
      4096, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true,
      useBlockRamContainerStorage = true,
      useBlockRamFormatStorage = true,
      enableFormatReadPrefetch = false),
    Array("--target-dir",
      "build/lz4_simple_int_decompressor_ram_storage_4096_no_prefetch")
  )
}
