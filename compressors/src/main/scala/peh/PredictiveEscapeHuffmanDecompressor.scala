/*
 * ReMoZ | peh | PredictiveEscapeHuffmanDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ByteUnpacker
import modularhwcomp.families.predictiveescapehuffman._
import modularhwcomp.formats.predictiveescapehuffman.{
  PredictiveEscapeFileRouter,
  PredictiveEscapeFixedPayloadParserCanonical,
  PredictiveEscapeHuffmanPayloadParser,
  PredictiveEscapeRawPayloadParser
}
import modularhwcomp.protocol._

/**
  * Complete validating inverse of [[PredictiveEscapeHuffmanCompressor]].
  *
  * The global PEH1 file is scalarized and routed only after its fixed header
  * has passed exact format validation. Raw, fixed-width, and sparse-Huffman
  * payloads use their independent strict parsers. Raw values replay directly;
  * fixed and Huffman records converge at the common semantic frame reader and
  * previous-reconstructed inverse. A command/header mismatch, malformed byte
  * frame, parser failure, or reconstruction failure aborts the transaction and
  * resets every stateful child before the next command is admitted.
  */
class PredictiveEscapeHuffmanDecompressor(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 64,
    val maxCodeEntries: Int = 64,
    val maxCodeBits: Int = 63,
    val inBytes: Int = 1,
    val useAddressedFrameReader: Boolean = false,
    val useExplicitFrameBlockRam: Boolean = false,
    val usePipelinedReconstructor: Boolean = false,
    val useRegisteredChildErrorBoundary: Boolean = false,
    val trustInternalFormatBoundaries: Boolean = false,
    val useScheduledFixedPayloadParser: Boolean = false,
    val useRegisteredPayloadBoundary: Boolean = false,
    val useRegisteredConfigBoundary: Boolean = false,
    val moduleId: Int = 721
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)
  require(inBytes >= 1)
  require(!useExplicitFrameBlockRam || useAddressedFrameReader,
    "explicit frame block RAM requires the addressed frame reader")
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val HeaderBytes = 40
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  val resetChildrenReg = RegInit(false.B)
  resetChildrenReg := false.B
  val childReset = reset.asBool || resetChildrenReg

  private val byteUnpacker = withReset(childReset) {
    Module(new ByteUnpacker(inBytes))
  }
  private val fileRouter = withReset(childReset) {
    Module(new PredictiveEscapeFileRouter(
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits
    ))
  }
  private val rawParser = withReset(childReset) {
    Module(new PredictiveEscapeRawPayloadParser(
      sampleBits,
      signedData,
      maxFrameSamples,
      validateHeaderInput = !trustInternalFormatBoundaries
    ))
  }
  private val fixedParser = withReset(childReset) {
    Module(new PredictiveEscapeFixedPayloadParserCanonical(
      sampleBits,
      signedData,
      maxFrameSamples,
      validateHeaderInput = !trustInternalFormatBoundaries,
      useScheduledParser = useScheduledFixedPayloadParser
    ))
  }
  private val huffmanParser = withReset(childReset) {
    Module(new PredictiveEscapeHuffmanPayloadParser(
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits,
      validateHeaderInput = !trustInternalFormatBoundaries
    ))
  }
  private val rawReader = withReset(childReset) {
    Module(new PredictiveEscapeRawFrameReader(
      sampleBits, signedData, maxFrameSamples))
  }
  private val frameReader = withReset(childReset) {
    Module(new PredictiveEscapeFrameReader(
      sampleBits,
      signedData,
      maxFrameSamples,
      useAddressedStorage = useAddressedFrameReader,
      useExplicitBlockRam = useExplicitFrameBlockRam
    ))
  }
  private val reconstructorIo: PredictiveEscapeReconstructorIO =
    if (usePipelinedReconstructor) {
      withReset(childReset) {
        Module(new PredictiveEscapeReconstructorPipelined(
          sampleBits, signedData, maxFrameSamples)).io
      }
    } else {
      withReset(childReset) {
        Module(new PredictiveEscapeReconstructor(
          sampleBits, signedData, maxFrameSamples)).io
      }
    }

  byteUnpacker.io.out <> fileRouter.io.in
  if (useRegisteredPayloadBoundary) {
    // A one-entry slot per mutually exclusive payload mode contains the
    // router's count/marker fanout before it reaches mode-specific parser
    // state. The slots add latency only; Decoupled ordering and markers remain
    // exact, and child reset discards an aborted file atomically.
    val rawPayloadQueue = withReset(childReset) {
      Module(new Queue(new ByteBeat(1), 1, pipe = false, flow = false))
    }
    val fixedPayloadQueue = withReset(childReset) {
      Module(new Queue(new ByteBeat(1), 1, pipe = false, flow = false))
    }
    val huffmanPayloadQueue = withReset(childReset) {
      Module(new Queue(new ByteBeat(1), 1, pipe = false, flow = false))
    }
    rawPayloadQueue.io.enq <> fileRouter.io.raw
    fixedPayloadQueue.io.enq <> fileRouter.io.fixed
    huffmanPayloadQueue.io.enq <> fileRouter.io.huffman
    rawParser.io.in <> rawPayloadQueue.io.deq
    fixedParser.io.in <> fixedPayloadQueue.io.deq
    huffmanParser.io.in <> huffmanPayloadQueue.io.deq
  } else {
    rawParser.io.in <> fileRouter.io.raw
    fixedParser.io.in <> fileRouter.io.fixed
    huffmanParser.io.in <> fileRouter.io.huffman
  }
  rawReader.io.in <> rawParser.io.out
  frameReader.io.config <> reconstructorIo.config
  reconstructorIo.in <> frameReader.io.out

  val activeReg = RegInit(false.B)
  val commandReg = Reg(new FrameCommand)
  val modeReg = RegInit(PredictiveEscapeMode.raw)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val headerKnownReg = RegInit(false.B)
  val inputBytesReg = RegInit(0.U(64.W))
  val inputEndedReg = RegInit(false.B)
  val expectedBytesReg = RegInit(0.U(64.W))
  val outputItemsReg = RegInit(0.U(64.W))
  val resultReg = Reg(new FrameResult(1))
  val resultValidReg = RegInit(false.B)
  val childErrorPendingReg =
    if (useRegisteredChildErrorBoundary) Some(RegInit(false.B)) else None
  val childErrorStatusReg =
    if (useRegisteredChildErrorBoundary)
      Some(RegInit(StreamStatus.InternalError))
    else None
  val childErrorPending =
    childErrorPendingReg.map(_.asBool).getOrElse(false.B)

  io.cfg.ready := !activeReg && !resultValidReg && !resetChildrenReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  def terminate(status: StreamStatus.Type, outputItems: UInt): Unit = {
    activeReg := false.B
    headerKnownReg := false.B
    childErrorPendingReg.foreach(_ := false.B)
    resetChildrenReg := true.B
    resultReg.frameId := commandReg.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg
    resultReg.outputItems(0) := outputItems
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := 0.U
    resultValidReg := true.B
  }

  val physicalNextBytes = inputBytesReg +& io.in.bits.nBytes
  val physicalMalformed =
    io.in.bits.nBytes === 0.U ||
      io.in.bits.nBytes > inBytes.U ||
      io.in.bits.frameStart =/= (inputBytesReg === 0.U) ||
      inputEndedReg ||
      (commandReg.inputCountKnown &&
        (physicalNextBytes > commandReg.inputItemCount ||
          io.in.bits.frameEnd =/=
            (physicalNextBytes === commandReg.inputItemCount)))

  byteUnpacker.io.in.valid :=
    activeReg && !childErrorPending && io.in.valid && !physicalMalformed
  byteUnpacker.io.in.bits := io.in.bits
  io.in.ready :=
    activeReg && !childErrorPending &&
      Mux(physicalMalformed, true.B, byteUnpacker.io.in.ready)

  when(activeReg && io.in.valid && physicalMalformed) {
    terminate(StreamStatus.ProtocolViolation, outputItemsReg)
  }.elsewhen(byteUnpacker.io.in.fire) {
    inputBytesReg := physicalNextBytes
    when(io.in.bits.frameEnd) {
      inputEndedReg := true.B
    }
  }

  val selectedConfigValid =
    fileRouter.io.rawConfig.valid ||
      fileRouter.io.fixedConfig.valid ||
      fileRouter.io.huffmanConfig.valid
  val selectedHeader = MuxCase(
    fileRouter.io.rawConfig.bits,
    Seq(
      fileRouter.io.fixedConfig.valid -> fileRouter.io.fixedConfig.bits,
      fileRouter.io.huffmanConfig.valid -> fileRouter.io.huffmanConfig.bits
    )
  )
  val selectedMode = MuxCase(
    PredictiveEscapeMode.raw,
    Seq(
      fileRouter.io.fixedConfig.valid -> PredictiveEscapeMode.fixed,
      fileRouter.io.huffmanConfig.valid -> PredictiveEscapeMode.huffman
    )
  )
  val selectedExpectedBytes =
    HeaderBytes.U(64.W) + selectedHeader.payloadByteCount
  val configLengthMismatch = commandReg.inputCountKnown &&
    commandReg.inputItemCount =/= selectedExpectedBytes
  val sourceLengthMismatch = commandReg.sourceCountKnown &&
    commandReg.sourceItemCount =/= selectedHeader.sampleCount
  val headerMismatch =
    selectedHeader.frameId =/= commandReg.frameId ||
      configLengthMismatch || sourceLengthMismatch ||
      inputBytesReg > selectedExpectedBytes

  if (useRegisteredConfigBoundary) {
    // The file router and command checks remain strict. One shared slot then
    // registers the already accepted header before it controls any mode
    // parser, containing length/mode fanout without triplicating header state.
    val configQueue = withReset(childReset) {
      Module(new Queue(new PredictiveEscapeHeader, 1,
        pipe = false, flow = false))
    }
    configQueue.io.enq.valid :=
      activeReg && selectedConfigValid && !headerMismatch
    configQueue.io.enq.bits := selectedHeader

    fileRouter.io.rawConfig.ready := activeReg &&
      fileRouter.io.rawConfig.valid &&
      Mux(headerMismatch, true.B, configQueue.io.enq.ready)
    fileRouter.io.fixedConfig.ready := activeReg &&
      fileRouter.io.fixedConfig.valid &&
      Mux(headerMismatch, true.B, configQueue.io.enq.ready)
    fileRouter.io.huffmanConfig.ready := activeReg &&
      fileRouter.io.huffmanConfig.valid &&
      Mux(headerMismatch, true.B, configQueue.io.enq.ready)

    rawParser.io.cfg.valid := configQueue.io.deq.valid &&
      configQueue.io.deq.bits.mode === PredictiveEscapeMode.raw
    fixedParser.io.cfg.valid := configQueue.io.deq.valid &&
      configQueue.io.deq.bits.mode === PredictiveEscapeMode.fixed
    huffmanParser.io.cfg.valid := configQueue.io.deq.valid &&
      configQueue.io.deq.bits.mode === PredictiveEscapeMode.huffman
    rawParser.io.cfg.bits := configQueue.io.deq.bits
    fixedParser.io.cfg.bits := configQueue.io.deq.bits
    huffmanParser.io.cfg.bits := configQueue.io.deq.bits
    configQueue.io.deq.ready := MuxLookup(
      configQueue.io.deq.bits.mode,
      false.B,
      Seq(
        PredictiveEscapeMode.raw -> rawParser.io.cfg.ready,
        PredictiveEscapeMode.fixed -> fixedParser.io.cfg.ready,
        PredictiveEscapeMode.huffman -> huffmanParser.io.cfg.ready
      )
    )
  } else {
    rawParser.io.cfg.valid :=
      activeReg && fileRouter.io.rawConfig.valid && !headerMismatch
    rawParser.io.cfg.bits := fileRouter.io.rawConfig.bits
    fileRouter.io.rawConfig.ready := activeReg && Mux(
      headerMismatch, true.B, rawParser.io.cfg.ready)
    fixedParser.io.cfg.valid :=
      activeReg && fileRouter.io.fixedConfig.valid && !headerMismatch
    fixedParser.io.cfg.bits := fileRouter.io.fixedConfig.bits
    fileRouter.io.fixedConfig.ready := activeReg && Mux(
      headerMismatch, true.B, fixedParser.io.cfg.ready)
    huffmanParser.io.cfg.valid :=
      activeReg && fileRouter.io.huffmanConfig.valid && !headerMismatch
    huffmanParser.io.cfg.bits := fileRouter.io.huffmanConfig.bits
    fileRouter.io.huffmanConfig.ready := activeReg && Mux(
      headerMismatch, true.B, huffmanParser.io.cfg.ready)
  }

  val selectedConfigFire =
    fileRouter.io.rawConfig.fire ||
      fileRouter.io.fixedConfig.fire ||
      fileRouter.io.huffmanConfig.fire
  when(activeReg && selectedConfigFire) {
    when(headerMismatch) {
      terminate(
        Mux(
          selectedHeader.frameId =/= commandReg.frameId ||
            configLengthMismatch || sourceLengthMismatch,
          StreamStatus.LengthMismatch,
          StreamStatus.MalformedStream
        ),
        outputItemsReg
      )
    }.otherwise {
      modeReg := selectedMode
      headerReg := selectedHeader
      headerKnownReg := true.B
      expectedBytesReg := selectedExpectedBytes
    }
  }

  frameReader.io.in.valid := headerKnownReg && Mux(
    modeReg === PredictiveEscapeMode.fixed,
    fixedParser.io.out.valid,
    huffmanParser.io.out.valid
  )
  frameReader.io.in.bits := Mux(
    modeReg === PredictiveEscapeMode.fixed,
    fixedParser.io.out.bits,
    huffmanParser.io.out.bits
  )
  fixedParser.io.out.ready := headerKnownReg &&
    modeReg === PredictiveEscapeMode.fixed && frameReader.io.in.ready
  huffmanParser.io.out.ready := headerKnownReg &&
    modeReg === PredictiveEscapeMode.huffman && frameReader.io.in.ready

  // The raw reader still publishes its validated embedded semantic config;
  // no reconstruction stage needs it, so acceptance merely permits replay.
  rawReader.io.config.ready := activeReg && headerKnownReg &&
    modeReg === PredictiveEscapeMode.raw

  val rawMode = headerKnownReg && modeReg === PredictiveEscapeMode.raw
  io.out.valid := activeReg && !childErrorPending && Mux(
    rawMode, rawReader.io.out.valid, reconstructorIo.out.valid)
  io.out.bits := Mux(rawMode, rawReader.io.out.bits, reconstructorIo.out.bits)
  rawReader.io.out.ready := activeReg && rawMode && io.out.ready
  reconstructorIo.out.ready := activeReg && headerKnownReg &&
    !rawMode && io.out.ready

  when(io.out.fire) {
    val nextOutputItems = outputItemsReg + io.out.bits.nSamples
    val outputMalformed =
      io.out.bits.nSamples =/= 1.U ||
        io.out.bits.frameStart =/= (outputItemsReg === 0.U) ||
        io.out.bits.frameEnd =/=
          (nextOutputItems === headerReg.sampleCount)
    outputItemsReg := nextOutputItems
    when(outputMalformed) {
      terminate(StreamStatus.LengthMismatch, nextOutputItems)
    }.elsewhen(io.out.bits.frameEnd) {
      val inputComplete = inputEndedReg &&
        inputBytesReg === expectedBytesReg
      terminate(
        Mux(inputComplete,
          StreamStatus.Success,
          StreamStatus.LengthMismatch),
        nextOutputItems
      )
    }
  }

  val childErrors = Seq(
    fileRouter.io.error,
    rawParser.io.error,
    fixedParser.io.error,
    huffmanParser.io.error,
    rawReader.io.error,
    frameReader.io.error,
    reconstructorIo.error
  )
  val childError = childErrors.map(_.valid).reduce(_ || _)
  val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits)
  )
  if (useRegisteredChildErrorBoundary) {
    when(activeReg && childError && !childErrorPendingReg.get) {
      childErrorPendingReg.get := true.B
      childErrorStatusReg.get := childErrorStatus
    }
    when(activeReg && childErrorPendingReg.get) {
      terminate(childErrorStatusReg.get, outputItemsReg)
    }
  } else {
    when(activeReg && childError) {
      terminate(childErrorStatus, outputItemsReg)
    }
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.elementBits === sampleBits.U &&
        io.cfg.bits.signedData === signedData.B &&
        io.cfg.bits.flags === 0.U &&
        (!io.cfg.bits.inputCountKnown ||
          io.cfg.bits.inputItemCount > HeaderBytes.U) &&
        (!io.cfg.bits.sourceCountKnown ||
          (io.cfg.bits.sourceItemCount =/= 0.U &&
            io.cfg.bits.sourceItemCount <= maxFrameSamples.U))

    commandReg := io.cfg.bits
    inputBytesReg := 0.U
    inputEndedReg := false.B
    expectedBytesReg := 0.U
    outputItemsReg := 0.U
    headerKnownReg := false.B
    modeReg := PredictiveEscapeMode.raw
    childErrorPendingReg.foreach(_ := false.B)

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
}

object EmitPredictiveEscapeHuffmanDecompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanDecompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      inBytes = 1
    ),
    Array("--target-dir", "build/predictive_escape_huffman_decompressor_u16")
  )
}

/** Emits the matching 64-sample validating UInt16 inverse for OOC routing. */
object EmitPredictiveEscapeHuffmanDecompressorUInt16Baseline64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanDecompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      inBytes = 1
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_decompressor_uint16_baseline_64"
    )
  )
}

/**
  * Emits the selected 64-sample UInt16 inverse with addressed validated replay.
  *
  * The byte grammar and mode-specific parsers are unchanged; only the common
  * fixed/Huffman record boundary is scanned into explicit dense and side
  * memories before reconstruction.
  */
object EmitPredictiveEscapeHuffmanDecompressorUInt16Addressed64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanDecompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      inBytes = 1,
      useAddressedFrameReader = true,
      useExplicitFrameBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_decompressor_uint16_addressed_64"
    )
  )
}

/**
  * Emits the selected 64-sample inverse with addressed replay and registered
  * reconstruction arithmetic.
  */
object EmitPredictiveEscapeHuffmanDecompressorUInt16AddressedPipelined64
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanDecompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      inBytes = 1,
      useAddressedFrameReader = true,
      useExplicitFrameBlockRam = true,
      usePipelinedReconstructor = true,
      useRegisteredChildErrorBoundary = true,
      trustInternalFormatBoundaries = true,
      useScheduledFixedPayloadParser = true,
      useRegisteredPayloadBoundary = true,
      useRegisteredConfigBoundary = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_decompressor_uint16_addressed_pipelined_64"
    )
  )
}

/**
  * Emits the matching production-depth UInt16 PEH1 inverse checkpoint.
  *
  * The selected 64-sample control cuts are preserved while addressed dense and
  * side capacity scales to 4,096 samples and the full 128-symbol alphabet.
  */
object EmitPredictiveEscapeHuffmanDecompressorUInt16AddressedPipelined4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanDecompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      inBytes = 1,
      useAddressedFrameReader = true,
      useExplicitFrameBlockRam = true,
      usePipelinedReconstructor = true,
      useRegisteredChildErrorBoundary = true,
      trustInternalFormatBoundaries = true,
      useScheduledFixedPayloadParser = true,
      useRegisteredPayloadBoundary = true,
      useRegisteredConfigBoundary = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_decompressor_uint16_addressed_pipelined_4096"
    )
  )
}
