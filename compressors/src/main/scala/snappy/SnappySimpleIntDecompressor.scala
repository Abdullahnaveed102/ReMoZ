/*
 * ReMoZ | snappy | SnappySimpleIntDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.snappy

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{ByteUnpacker, ScalarFormatLittleEndian}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.formats.snappy._
import modularhwcomp.families.lz.LzHistoryReplay
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/**
  * Bounded inverse of the reference-compatible `snappy_simple_INT` compressor.
  *
  * `SNI1` validation and overlapping history replay remain separate modules.
  * The baseline keeps distinct raw-record parsing and token expansion; the
  * selectable timing recipe fuses those stages into validated narrow tokens.
  * Both architectures preserve the exact raw Snappy format and feed the same
  * shared history contract.
  */
class SnappySimpleIntDecompressor(
    val maxFrameBytes: Int = 64,
    val tokenLiteralBytes: Int = 8,
    val inBytes: Int = 4,
    val moduleId: Int = 531,
    val useBlockRamHistory: Boolean = false,
    val registerParserInput: Boolean = false,
    val useDirectTokenParser: Boolean = false,
    val useBlockRamContainerStorage: Boolean = false,
    val useBlockRamFormatStorage: Boolean = false,
    val sourceFormat: Option[ScalarFormat] = None,
    val enableFormatReadPrefetch: Boolean = true,
    val forwardFormatRamResponse: Boolean = false,
    val overlapContainerRamReplay: Boolean = false
) extends Module {
  require(maxFrameBytes >= 4 && isPow2(maxFrameBytes))
  require(tokenLiteralBytes >= 1 && tokenLiteralBytes <= maxFrameBytes)
  require(!forwardFormatRamResponse || (useDirectTokenParser && useBlockRamFormatStorage),
    "format response forwarding requires the RAM-backed direct parser")
  require(!useBlockRamFormatStorage || useDirectTokenParser,
    "RAM-backed format storage requires the direct token parser")
  require(inBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))
  sourceFormat.foreach(ScalarFormatLittleEndian.requireSupported)

  private val maxPayloadBytes =
    maxFrameBytes + maxFrameBytes / 6 + 32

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
    Module(new SnappyContainerReader(
      maxPayloadBytes, maxFrameBytes, useBlockRamContainerStorage, overlapContainerRamReplay))
  }
  val formatInput = Wire(Decoupled(new ByteBeat(1)))
  val formatHeader = Wire(Decoupled(new SnappyRawHeader))
  val formatTokens = Wire(Decoupled(new LzToken(tokenLiteralBytes)))
  val formatCfg = Wire(Decoupled(new FrameCommand))
  val formatDone = Wire(Decoupled(new SnappyRawSummary))
  val formatError = Wire(Valid(StreamStatus()))

  if (useDirectTokenParser) {
    val directParser = withReset(childReset) {
      Module(new SnappyRawTokenParser(
        maxPayloadBytes, maxFrameBytes, tokenLiteralBytes,
        useBlockRamFormatStorage, enableFormatReadPrefetch, forwardFormatRamResponse))
    }
    directParser.io.in <> formatInput
    formatHeader <> directParser.io.header
    formatTokens <> directParser.io.out
    formatCfg.ready := true.B
    formatDone <> directParser.io.done
    formatError.valid := directParser.io.error.valid
    formatError.bits := directParser.io.error.bits
  } else {
    val rawParser = withReset(childReset) {
      Module(new SnappyRawParser(
        maxFrameBytes, maxPayloadBytes, maxFrameBytes))
    }
    val recordExpander = withReset(childReset) {
      Module(new SnappyRecordTokenExpander(
        maxFrameBytes, tokenLiteralBytes))
    }
    rawParser.io.in <> formatInput
    formatHeader <> rawParser.io.header
    recordExpander.io.in <> rawParser.io.out
    formatTokens <> recordExpander.io.out
    recordExpander.io.cfg <> formatCfg
    formatDone <> rawParser.io.done
    formatError.valid :=
      rawParser.io.error.valid || recordExpander.io.error.valid
    formatError.bits := Mux(
      rawParser.io.error.valid,
      rawParser.io.error.bits,
      recordExpander.io.error.bits)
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
  val decodedHeaderReg      = Reg(new IntCodecDecodedHeader)
  val containerHeaderReg    = RegInit(false.B)
  val bodyEnabledReg        = RegInit(false.B)
  val expanderCfgPendingReg = RegInit(false.B)
  val historyCfgPendingReg  = RegInit(false.B)
  val inputBytesReg         = RegInit(0.U(64.W))
  val outputBytesReg        = RegInit(0.U(64.W))
  val parserDoneReg         = RegInit(false.B)
  val historyDoneReg        = RegInit(false.B)
  val recordCountReg        = RegInit(0.U(32.W))
  val resultReg             = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !expanderCfgPendingReg && !historyCfgPendingReg

  byteUnpacker.io.in.valid := activeReg && io.in.valid
  byteUnpacker.io.in.bits  := io.in.bits
  io.in.ready              := activeReg && byteUnpacker.io.in.ready

  containerReader.io.header.ready := activeReg && !containerHeaderReg
  if (registerParserInput) {
    val parserInputBuffer = withReset(childReset) {
      Module(new ElasticBuffer(new ByteBeat(1), entries = 1))
    }
    parserInputBuffer.io.in.valid := activeReg && bodyEnabledReg &&
      containerReader.io.out.valid
    parserInputBuffer.io.in.bits := containerReader.io.out.bits
    containerReader.io.out.ready := activeReg && bodyEnabledReg &&
      parserInputBuffer.io.in.ready
    formatInput <> parserInputBuffer.io.out
  } else {
    formatInput.valid := activeReg && bodyEnabledReg &&
      containerReader.io.out.valid
    formatInput.bits := containerReader.io.out.bits
    containerReader.io.out.ready := activeReg && bodyEnabledReg &&
      formatInput.ready
  }

  formatHeader.ready := activeReg &&
    !expanderCfgPendingReg && !historyCfgPendingReg
  formatDone.ready := true.B

  formatCfg.valid := expanderCfgPendingReg
  formatCfg.bits.contractVersion := ProtocolVersion.current.U
  formatCfg.bits.frameId := commandReg.frameId
  formatCfg.bits.inputCountKnown := false.B
  formatCfg.bits.inputItemCount := 0.U
  formatCfg.bits.sourceCountKnown := true.B
  formatCfg.bits.sourceItemCount :=
    decodedHeaderReg.sourceBytes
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

  history.io.result.ready := true.B

  io.result.valid := resultValidReg
  io.result.bits  := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val widthSupported = sourceFormat match {
      case Some(format) => io.cfg.bits.elementBits === format.storageBits.U
      case None => io.cfg.bits.elementBits === 8.U ||
        io.cfg.bits.elementBits === 16.U ||
        io.cfg.bits.elementBits === 32.U
    }
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      widthSupported && !io.cfg.bits.signedData &&
      (!io.cfg.bits.inputCountKnown ||
        io.cfg.bits.inputItemCount >= 25.U) &&
      (!io.cfg.bits.sourceCountKnown ||
        io.cfg.bits.sourceItemCount <= maxFrameBytes.U)

    commandReg            := io.cfg.bits
    inputBytesReg         := 0.U
    outputBytesReg        := 0.U
    parserDoneReg         := false.B
    historyDoneReg        := false.B
    recordCountReg        := 0.U
    containerHeaderReg    := false.B
    bodyEnabledReg        := false.B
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
      "SnappySimpleIntDecompressor nBytes exceeds physical input width")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "SnappySimpleIntDecompressor frameStart must mark the first file byte")
    when(commandReg.inputCountKnown) {
      assert(nextBytes <= commandReg.inputItemCount,
        "SnappySimpleIntDecompressor input exceeds configured file bytes")
      when(io.in.bits.frameEnd) {
        assert(nextBytes === commandReg.inputItemCount,
          "SnappySimpleIntDecompressor final file length differs from command")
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

    decodedHeaderReg   := containerReader.io.header.bits
    containerHeaderReg := true.B
    when(widthMismatch || sourceMismatch) {
      pipelineResetReg         := true.B
      activeReg                := false.B
      resultReg.frameId        := commandReg.frameId
      resultReg.status         := StreamStatus.LengthMismatch
      resultReg.sourceId       := moduleId.U
      resultReg.inputItems     := inputBytesReg
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount     := 0.U
      resultValidReg           := true.B
    }.otherwise {
      bodyEnabledReg := true.B
    }
  }

  when(formatHeader.fire) {
    val rawSourceMismatch =
      formatHeader.bits.sourceBytes =/=
        decodedHeaderReg.sourceBytes
    when(rawSourceMismatch) {
      pipelineResetReg         := true.B
      activeReg                := false.B
      resultReg.frameId        := commandReg.frameId
      resultReg.status         := StreamStatus.LengthMismatch
      resultReg.sourceId       := moduleId.U
      resultReg.inputItems     := inputBytesReg
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount     := 0.U
      resultValidReg           := true.B
    }.otherwise {
      expanderCfgPendingReg := (!useDirectTokenParser).B
      historyCfgPendingReg  := true.B
    }
  }

  when(io.out.fire) {
    outputBytesReg := outputBytesReg + 1.U
  }

  val parserCompletes = formatDone.fire
  when(parserCompletes) {
    parserDoneReg  := true.B
    recordCountReg := formatDone.bits.recordCount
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
    val finalRecordCount = Mux(
      parserCompletes,
      formatDone.bits.recordCount,
      recordCountReg
    )
    activeReg                := false.B
    resultReg.frameId        := commandReg.frameId
    resultReg.status         := StreamStatus.Success
    resultReg.sourceId       := moduleId.U
    resultReg.inputItems     := inputBytesReg
    resultReg.outputItems(0) := finalOutputBytes
    resultReg.outputBytes(0) := finalOutputBytes
    resultReg.blockCount     := finalRecordCount
    resultValidReg           := true.B
  }

  val readerError = containerReader.io.error.valid
  val parserError = formatError.valid
  val historyError = history.io.result.valid &&
    history.io.result.bits.status =/= StreamStatus.Success
  val anyError =
    readerError || parserError || historyError
  val errorStatus = Mux(readerError, containerReader.io.error.bits,
    Mux(parserError, formatError.bits,
      history.io.result.bits.status))

  when(anyError && activeReg) {
    pipelineResetReg          := true.B
    activeReg                 := false.B
    bodyEnabledReg            := false.B
    expanderCfgPendingReg     := false.B
    historyCfgPendingReg      := false.B
    resultReg.frameId         := commandReg.frameId
    resultReg.status          := errorStatus
    resultReg.sourceId        := moduleId.U
    resultReg.inputItems      := inputBytesReg
    resultReg.outputItems(0)  := outputBytesReg
    resultReg.outputBytes(0)  := outputBytesReg
    resultReg.blockCount      := recordCountReg
    resultValidReg            := true.B
  }

  // Preserve the constructor used by clients compiled before the opt-in alternative.
  def this(cap: Int, lanes: Int, bus: Int, id: Int, rh: Boolean, registered: Boolean,
      direct: Boolean, rc: Boolean, rf: Boolean, fmt: Option[ScalarFormat],
      prefetch: Boolean, fwd: Boolean) =
    this(cap, lanes, bus, id, rh, registered, direct, rc, rf, fmt, prefetch, fwd, false)
  def this(cap: Int, lanes: Int, bus: Int, id: Int, rh: Boolean, registered: Boolean,
      direct: Boolean, rc: Boolean, rf: Boolean, fmt: Option[ScalarFormat], prefetch: Boolean) =
    this(cap, lanes, bus, id, rh, registered, direct, rc, rf, fmt, prefetch, false)
}

object EmitSnappySimpleIntDecompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappySimpleIntDecompressor(64, 8, 4),
    Array("--target-dir", "build/snappy_simple_int_decompressor")
  )
}

object EmitSnappySimpleIntDecompressorBlockRamHistory extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappySimpleIntDecompressor(
      64, 8, 4, useBlockRamHistory = true),
    Array("--target-dir", "build/snappy_simple_int_decompressor_bram_history")
  )
}

object EmitSnappySimpleIntDecompressorDirectTokens extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappySimpleIntDecompressor(
      64, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true),
    Array("--target-dir",
      "build/snappy_simple_int_decompressor_direct_tokens")
  )
}

object EmitSnappySimpleIntDecompressorRamStorage4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappySimpleIntDecompressor(
      4096, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true,
      useBlockRamContainerStorage = true,
      useBlockRamFormatStorage = true),
    Array("--target-dir",
      "build/snappy_simple_int_decompressor_ram_storage_4096")
  )
}

object EmitSnappySimpleIntDecompressorRamStorage4096NoPrefetch extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappySimpleIntDecompressor(
      4096, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true,
      useBlockRamContainerStorage = true,
      useBlockRamFormatStorage = true,
      enableFormatReadPrefetch = false),
    Array("--target-dir",
      "build/snappy_simple_int_decompressor_ram_storage_4096_no_prefetch")
  )
}
