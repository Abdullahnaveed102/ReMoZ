/*
 * ReMoZ | peh | PredictiveEscapeHuffmanDecompressorAddressed
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ByteUnpacker
import modularhwcomp.families.predictiveescapehuffman.{
  PredictiveEscapeFrameReplayAddressed,
  PredictiveEscapeRawFrameReplayAddressed,
  PredictiveEscapeReconstructorPipelined
}
import modularhwcomp.formats.predictiveescapehuffman.{
  PredictiveEscapeFileRouter,
  PredictiveEscapeFixedPayloadStoreAddressed,
  PredictiveEscapeHuffmanPayloadStoreAddressed,
  PredictiveEscapeRawPayloadStoreAddressed
}
import modularhwcomp.protocol._

/**
  * Production-depth validating inverse of the exact PEH1 file format.
  *
  * The proven header router and mode-specific byte grammars are retained, but
  * raw samples, fixed codes, Huffman-decoded symbols, and escape values are
  * written directly into addressed BRAM stores. Narrow replay clients later
  * issue one read at a time; fixed and Huffman modes converge at the same
  * pipelined previous-reconstructed inverse. Consequently no public or
  * retained signal scales with `maxFrameSamples`, while raw/fixed/Huffman
  * bytes and all command/result semantics remain compatible with the bounded
  * [[PredictiveEscapeHuffmanDecompressor]] oracle.
  */
class PredictiveEscapeHuffmanDecompressorAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val inBytes: Int = 1,
    val useExplicitBlockRam: Boolean = true,
    val moduleId: Int = 722
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)
  require(inBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val HeaderBytes = 40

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
      sampleBits, signedData, maxFrameSamples, maxCodeEntries, maxCodeBits))
  }
  private val rawParser = withReset(childReset) {
    Module(new PredictiveEscapeRawPayloadStoreAddressed(
      sampleBits, signedData, maxFrameSamples,
      validateHeaderInput = false,
      useExplicitBlockRam = useExplicitBlockRam))
  }
  private val fixedParser = withReset(childReset) {
    Module(new PredictiveEscapeFixedPayloadStoreAddressed(
      sampleBits, signedData, maxFrameSamples,
      validateHeaderInput = false,
      useExplicitBlockRam = useExplicitBlockRam))
  }
  private val huffmanParser = withReset(childReset) {
    Module(new PredictiveEscapeHuffmanPayloadStoreAddressed(
      sampleBits, signedData, maxFrameSamples, maxCodeEntries, maxCodeBits,
      validateHeaderInput = false,
      useExplicitBlockRam = useExplicitBlockRam))
  }
  private val rawReplay = withReset(childReset) {
    Module(new PredictiveEscapeRawFrameReplayAddressed(
      sampleBits, signedData, maxFrameSamples))
  }
  private val frameReplay = withReset(childReset) {
    Module(new PredictiveEscapeFrameReplayAddressed(
      sampleBits, signedData, maxFrameSamples))
  }
  private val reconstructor = withReset(childReset) {
    Module(new PredictiveEscapeReconstructorPipelined(
      sampleBits, signedData, maxFrameSamples))
  }

  byteUnpacker.io.out <> fileRouter.io.in

  // Isolate the global payload router from mode-local parser state. Exactly
  // one queue is active for a validated header, so these slots add no format
  // ambiguity and are discarded atomically on transaction reset.
  private val rawPayloadQueue = withReset(childReset) {
    Module(new Queue(new ByteBeat(1), 1, pipe = false, flow = false))
  }
  private val fixedPayloadQueue = withReset(childReset) {
    Module(new Queue(new ByteBeat(1), 1, pipe = false, flow = false))
  }
  private val huffmanPayloadQueue = withReset(childReset) {
    Module(new Queue(new ByteBeat(1), 1, pipe = false, flow = false))
  }
  rawPayloadQueue.io.enq <> fileRouter.io.raw
  fixedPayloadQueue.io.enq <> fileRouter.io.fixed
  huffmanPayloadQueue.io.enq <> fileRouter.io.huffman
  rawParser.io.in <> rawPayloadQueue.io.deq
  fixedParser.io.in <> fixedPayloadQueue.io.deq
  huffmanParser.io.in <> huffmanPayloadQueue.io.deq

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
  val childErrorPendingReg = RegInit(false.B)
  val childErrorStatusReg = RegInit(StreamStatus.InternalError)

  io.cfg.ready :=
    !activeReg && !resultValidReg && !resetChildrenReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  def terminate(status: StreamStatus.Type, outputItems: UInt): Unit = {
    activeReg := false.B
    headerKnownReg := false.B
    childErrorPendingReg := false.B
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
    activeReg && !childErrorPendingReg && io.in.valid && !physicalMalformed
  byteUnpacker.io.in.bits := io.in.bits
  io.in.ready := activeReg && !childErrorPendingReg &&
    Mux(physicalMalformed, true.B, byteUnpacker.io.in.ready)

  when(activeReg && io.in.valid && physicalMalformed) {
    terminate(StreamStatus.ProtocolViolation, outputItemsReg)
  }.elsewhen(byteUnpacker.io.in.fire) {
    inputBytesReg := physicalNextBytes
    when(io.in.bits.frameEnd) { inputEndedReg := true.B }
  }

  val selectedConfigValid =
    fileRouter.io.rawConfig.valid ||
      fileRouter.io.fixedConfig.valid ||
      fileRouter.io.huffmanConfig.valid
  val selectedHeader = MuxCase(fileRouter.io.rawConfig.bits, Seq(
    fileRouter.io.fixedConfig.valid -> fileRouter.io.fixedConfig.bits,
    fileRouter.io.huffmanConfig.valid -> fileRouter.io.huffmanConfig.bits
  ))
  val selectedMode = MuxCase(PredictiveEscapeMode.raw, Seq(
    fileRouter.io.fixedConfig.valid -> PredictiveEscapeMode.fixed,
    fileRouter.io.huffmanConfig.valid -> PredictiveEscapeMode.huffman
  ))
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

  private val configQueue = withReset(childReset) {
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

  // Raw addressed storage has a dense-only replay client.
  rawReplay.io.descriptor <> rawParser.io.descriptor
  rawParser.io.denseRead <> rawReplay.io.denseRead
  rawReplay.io.denseIn <> rawParser.io.denseOut
  rawParser.io.release <> rawReplay.io.release
  rawReplay.io.config.ready := activeReg && headerKnownReg &&
    modeReg === PredictiveEscapeMode.raw

  // Fixed and Huffman stores share one narrow replay/reconstruction boundary.
  val fixedMode = headerKnownReg && modeReg === PredictiveEscapeMode.fixed
  val huffmanMode = headerKnownReg && modeReg === PredictiveEscapeMode.huffman
  frameReplay.io.descriptor.valid :=
    Mux(fixedMode, fixedParser.io.descriptor.valid,
      Mux(huffmanMode, huffmanParser.io.descriptor.valid, false.B))
  frameReplay.io.descriptor.bits :=
    Mux(fixedMode, fixedParser.io.descriptor.bits,
      huffmanParser.io.descriptor.bits)
  fixedParser.io.descriptor.ready :=
    fixedMode && frameReplay.io.descriptor.ready
  huffmanParser.io.descriptor.ready :=
    huffmanMode && frameReplay.io.descriptor.ready

  fixedParser.io.denseRead.valid :=
    fixedMode && frameReplay.io.denseRead.valid
  fixedParser.io.denseRead.bits := frameReplay.io.denseRead.bits
  huffmanParser.io.denseRead.valid :=
    huffmanMode && frameReplay.io.denseRead.valid
  huffmanParser.io.denseRead.bits := frameReplay.io.denseRead.bits
  frameReplay.io.denseRead.ready := Mux(
    fixedMode, fixedParser.io.denseRead.ready,
    Mux(huffmanMode, huffmanParser.io.denseRead.ready, false.B))

  frameReplay.io.denseIn.valid := Mux(
    fixedMode, fixedParser.io.denseOut.valid,
    Mux(huffmanMode, huffmanParser.io.denseOut.valid, false.B))
  frameReplay.io.denseIn.bits := Mux(
    fixedMode, fixedParser.io.denseOut.bits,
    huffmanParser.io.denseOut.bits)
  fixedParser.io.denseOut.ready := fixedMode && frameReplay.io.denseIn.ready
  huffmanParser.io.denseOut.ready :=
    huffmanMode && frameReplay.io.denseIn.ready

  fixedParser.io.sideRead.valid := fixedMode && frameReplay.io.sideRead.valid
  fixedParser.io.sideRead.bits := frameReplay.io.sideRead.bits
  huffmanParser.io.sideRead.valid :=
    huffmanMode && frameReplay.io.sideRead.valid
  huffmanParser.io.sideRead.bits := frameReplay.io.sideRead.bits
  frameReplay.io.sideRead.ready := Mux(
    fixedMode, fixedParser.io.sideRead.ready,
    Mux(huffmanMode, huffmanParser.io.sideRead.ready, false.B))

  frameReplay.io.sideIn.valid := Mux(
    fixedMode, fixedParser.io.sideOut.valid,
    Mux(huffmanMode, huffmanParser.io.sideOut.valid, false.B))
  frameReplay.io.sideIn.bits := Mux(
    fixedMode, fixedParser.io.sideOut.bits,
    huffmanParser.io.sideOut.bits)
  fixedParser.io.sideOut.ready := fixedMode && frameReplay.io.sideIn.ready
  huffmanParser.io.sideOut.ready := huffmanMode && frameReplay.io.sideIn.ready

  fixedParser.io.release.valid := fixedMode && frameReplay.io.release.valid
  fixedParser.io.release.bits := frameReplay.io.release.bits
  huffmanParser.io.release.valid :=
    huffmanMode && frameReplay.io.release.valid
  huffmanParser.io.release.bits := frameReplay.io.release.bits
  frameReplay.io.release.ready := Mux(
    fixedMode, fixedParser.io.release.ready,
    Mux(huffmanMode, huffmanParser.io.release.ready, false.B))

  reconstructor.io.config <> frameReplay.io.config
  reconstructor.io.in <> frameReplay.io.out

  val rawMode = headerKnownReg && modeReg === PredictiveEscapeMode.raw
  io.out.valid := activeReg && !childErrorPendingReg && Mux(
    rawMode, rawReplay.io.out.valid, reconstructor.io.out.valid)
  io.out.bits := Mux(rawMode, rawReplay.io.out.bits, reconstructor.io.out.bits)
  rawReplay.io.out.ready := activeReg && rawMode && io.out.ready
  reconstructor.io.out.ready :=
    activeReg && headerKnownReg && !rawMode && io.out.ready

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
      val inputComplete =
        inputEndedReg && inputBytesReg === expectedBytesReg
      terminate(
        Mux(inputComplete, StreamStatus.Success,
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
    rawReplay.io.error,
    frameReplay.io.error,
    reconstructor.io.error
  )
  val childError = childErrors.map(_.valid).reduce(_ || _)
  val childErrorStatus = MuxCase(StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  when(activeReg && childError && !childErrorPendingReg) {
    childErrorPendingReg := true.B
    childErrorStatusReg := childErrorStatus
  }
  when(activeReg && childErrorPendingReg) {
    terminate(childErrorStatusReg, outputItemsReg)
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
    childErrorPendingReg := false.B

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

/** Emits the complete production-depth UInt16 addressed PEH1 inverse. */
object EmitPredictiveEscapeHuffmanDecompressorAddressedUInt16_4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanDecompressorAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      inBytes = 1,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_decompressor_addressed_uint16_4096"
    )
  )
}
