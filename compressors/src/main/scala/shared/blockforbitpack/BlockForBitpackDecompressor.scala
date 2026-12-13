/*
 * ReMoZ | shared / blockforbitpack | BlockForBitpackDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.blockforbitpack

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  ByteUnpacker,
  ScalarSampleLittleEndianParser
}
import modularhwcomp.blocking.BlockExpander
import modularhwcomp.coding.{
  BlockOffsetDecoder,
  SerialFixedWidthBlockUnpacker
}
import modularhwcomp.formats.blockforbitpack.{
  BlockForBitpackBlockParser,
  BlockForBitpackHeader,
  BlockForBitpackHeaderParser
}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._

/**
  * Validating exact inverse of [[BlockForBitpackCompressor]].
  *
  * The fixed header selects raw scalar decoding or BFP1 block parsing. In the
  * compressed path, the parser derives each block count from the frame, checks
  * widths, section sizes, cumulative bit counts, and zero padding, then hands
  * the bounded record to the reusable serial unpacker, exact offset inverse,
  * and block expander. Any malformed stream resets every child before the next
  * command can be accepted.
  */
class BlockForBitpackDecompressor(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val blockSize: Int = 64,
    val inBytes: Int = 4,
    val moduleId: Int = 647
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(blockSize >= 1 && blockSize <= 255)
  require((blockSize & (blockSize - 1)) == 0)
  require(inBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val HeaderBytes = 28

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetRequestReg = RegInit(false.B)
  val pipelineResetReg = RegNext(pipelineResetRequestReg, false.B)
  pipelineResetRequestReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val byteUnpack = withReset(childReset) {
    Module(new ByteUnpacker(inBytes))
  }
  private val byteStage = withReset(childReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 1))
  }
  private val headerParser = withReset(childReset) {
    Module(new BlockForBitpackHeaderParser(
      sampleBits, maxFrameSamples, blockSize))
  }
  private val rawParser = withReset(childReset) {
    Module(new ScalarSampleLittleEndianParser(sampleBits))
  }
  private val blockParser = withReset(childReset) {
    Module(new BlockForBitpackBlockParser(
      sampleBits, maxFrameSamples, blockSize))
  }
  private val fixedUnpacker = withReset(childReset) {
    Module(new SerialFixedWidthBlockUnpacker(sampleBits, blockSize))
  }
  private val offsetDecoder = withReset(childReset) {
    Module(new BlockOffsetDecoder(sampleBits, blockSize))
  }
  private val expander = withReset(childReset) {
    Module(new BlockExpander(sampleBits, blockSize))
  }

  byteStage.io.in <> byteUnpack.io.out
  fixedUnpacker.io.in <> blockParser.io.out
  offsetDecoder.io.in <> fixedUnpacker.io.out
  expander.io.in <> offsetDecoder.io.out

  object State extends ChiselEnum {
    val idle, header, raw, body = Value
  }
  val stateReg = RegInit(State.idle)
  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val commandReg = Reg(new FrameCommand)
  val headerReg = Reg(new BlockForBitpackHeader)
  val headerKnownReg = RegInit(false.B)
  val headerFinalEndReg = RegInit(false.B)
  val parserCfgPendingReg = RegInit(false.B)
  val inputBytesReg = RegInit(0.U(32.W))
  val scalarBytesReg = RegInit(0.U(32.W))
  val sectionBytesReg = RegInit(0.U(32.W))
  val expectedTotalBytesReg = RegInit(0.U(32.W))
  val inputEndedReg = RegInit(false.B)
  val outputItemsReg = RegInit(0.U(32.W))
  val decodedBlocksReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready :=
    stateReg === State.idle && !activeReg && !resultValidReg &&
      !pipelineResetRequestReg && !pipelineResetReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  def terminate(
      status: StreamStatus.Type,
      inputItems: UInt,
      outputItems: UInt,
      blockCount: UInt
  ): Unit = {
    activeReg := false.B
    stateReg := State.idle
    pipelineResetRequestReg := true.B
    resultReg.frameId := commandReg.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItems
    resultReg.outputItems(0) := outputItems
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := blockCount
    resultValidReg := true.B
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.elementBits === sampleBits.U &&
        !io.cfg.bits.signedData &&
        io.cfg.bits.flags === 0.U &&
        (!io.cfg.bits.inputCountKnown ||
          io.cfg.bits.inputItemCount >= HeaderBytes.U)

    commandReg := io.cfg.bits
    headerKnownReg := false.B
    headerFinalEndReg := false.B
    parserCfgPendingReg := false.B
    inputBytesReg := 0.U
    scalarBytesReg := 0.U
    sectionBytesReg := 0.U
    expectedTotalBytesReg := 0.U
    inputEndedReg := false.B
    outputItemsReg := 0.U
    decodedBlocksReg := 0.U

    when(supported) {
      activeReg := true.B
      stateReg := State.header
    }.otherwise {
      activeReg := false.B
      stateReg := State.idle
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

  byteUnpack.io.in.valid :=
    activeReg && io.in.valid && !physicalMalformed
  byteUnpack.io.in.bits := io.in.bits
  io.in.ready :=
    activeReg && Mux(physicalMalformed, true.B, byteUnpack.io.in.ready)

  when(activeReg && io.in.valid && physicalMalformed) {
    terminate(
      StreamStatus.ProtocolViolation,
      inputBytesReg,
      outputItemsReg,
      decodedBlocksReg
    )
  }.elsewhen(byteUnpack.io.in.fire) {
    inputBytesReg := physicalNextBytes(31, 0)
    when(io.in.bits.frameEnd) {
      inputEndedReg := true.B
    }
  }

  headerParser.io.in.valid := false.B
  headerParser.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))
  headerParser.io.out.ready := activeReg && stateReg === State.header
  rawParser.io.in.valid := false.B
  rawParser.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))
  blockParser.io.in.valid := false.B
  blockParser.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))

  blockParser.io.cfg.valid := parserCfgPendingReg
  blockParser.io.cfg.bits.frameId := commandReg.frameId
  blockParser.io.cfg.bits.sampleCount :=
    headerReg.sampleCount
  blockParser.io.cfg.bits.blockCount :=
    headerReg.blockCount
  blockParser.io.cfg.bits.blockSize :=
    headerReg.blockSize
  blockParser.io.cfg.bits.entropyBitCount :=
    headerReg.entropyBitCount
  blockParser.io.cfg.bits.payloadByteCount :=
    headerReg.payloadByteCount
  when(blockParser.io.cfg.fire) {
    parserCfgPendingReg := false.B
  }

  val sectionTarget = Mux(
    stateReg === State.header,
    HeaderBytes.U(32.W),
    headerReg.payloadByteCount
  )
  val sectionFinal = sectionBytesReg + 1.U === sectionTarget

  val routedByte = Wire(new ByteBeat(1))
  routedByte.data := byteStage.io.out.bits.data
  routedByte.nBytes := 1.U
  routedByte.frameStart := sectionBytesReg === 0.U
  routedByte.frameEnd := sectionFinal

  val sectionReady = MuxCase(false.B, Seq(
    (stateReg === State.header) -> headerParser.io.in.ready,
    (stateReg === State.raw) -> rawParser.io.in.ready,
    (stateReg === State.body) ->
      (!parserCfgPendingReg && blockParser.io.in.ready)
  ))

  val scalarNextBytes = scalarBytesReg + 1.U
  val scalarMarkerMalformed =
    byteStage.io.out.bits.nBytes =/= 1.U ||
      byteStage.io.out.bits.frameStart =/= (scalarBytesReg === 0.U) ||
      Mux(
        headerKnownReg,
        scalarNextBytes > expectedTotalBytesReg ||
          byteStage.io.out.bits.frameEnd =/=
            (scalarNextBytes === expectedTotalBytesReg),
        byteStage.io.out.bits.frameEnd &&
          scalarNextBytes < HeaderBytes.U
      )
  val routeValid =
    activeReg && byteStage.io.out.valid && !scalarMarkerMalformed
  byteStage.io.out.ready :=
    activeReg && Mux(scalarMarkerMalformed, true.B, sectionReady)

  headerParser.io.in.valid :=
    routeValid && stateReg === State.header
  headerParser.io.in.bits := routedByte
  rawParser.io.in.valid :=
    routeValid && stateReg === State.raw
  rawParser.io.in.bits := routedByte
  blockParser.io.in.valid :=
    routeValid && stateReg === State.body &&
      !parserCfgPendingReg
  blockParser.io.in.bits := routedByte

  when(byteStage.io.out.fire) {
    when(scalarMarkerMalformed) {
      terminate(
        StreamStatus.MalformedStream,
        inputBytesReg,
        outputItemsReg,
        decodedBlocksReg
      )
    }.otherwise {
      scalarBytesReg := scalarNextBytes
      sectionBytesReg := sectionBytesReg + 1.U
      when(stateReg === State.header && sectionFinal) {
        headerFinalEndReg := byteStage.io.out.bits.frameEnd
      }
    }
  }

  when(headerParser.io.out.fire) {
    val expectedTotal =
      HeaderBytes.U(32.W) + headerParser.io.out.bits.payloadByteCount
    val commandLengthMismatch =
      commandReg.inputCountKnown &&
        commandReg.inputItemCount =/= expectedTotal
    val sourceMismatch =
      commandReg.sourceCountKnown &&
        commandReg.sourceItemCount =/=
          headerParser.io.out.bits.sampleCount
    val endedAtHeaderMismatch =
      headerFinalEndReg =/= (expectedTotal === HeaderBytes.U) ||
        inputBytesReg > expectedTotal

    when(commandLengthMismatch || sourceMismatch ||
        endedAtHeaderMismatch) {
      terminate(
        Mux(
          sourceMismatch || commandLengthMismatch,
          StreamStatus.LengthMismatch,
          StreamStatus.MalformedStream
        ),
        inputBytesReg,
        0.U,
        0.U
      )
    }.otherwise {
      headerReg := headerParser.io.out.bits
      headerKnownReg := true.B
      expectedTotalBytesReg := expectedTotal
      sectionBytesReg := 0.U
      when(headerParser.io.out.bits.sampleCount === 0.U) {
        terminate(StreamStatus.Success, inputBytesReg, 0.U, 0.U)
      }.elsewhen(headerParser.io.out.bits.raw) {
        stateReg := State.raw
      }.otherwise {
        parserCfgPendingReg := true.B
        stateReg := State.body
      }
    }
  }

  io.out.valid := Mux(
    stateReg === State.raw,
    rawParser.io.out.valid,
    stateReg === State.body && expander.io.out.valid
  )
  io.out.bits := Mux(
    stateReg === State.raw,
    rawParser.io.out.bits,
    expander.io.out.bits
  )
  rawParser.io.out.ready :=
    stateReg === State.raw && io.out.ready
  expander.io.out.ready :=
    stateReg === State.body && io.out.ready

  when(blockParser.io.out.fire) {
    decodedBlocksReg := decodedBlocksReg + 1.U
  }

  when(io.out.fire) {
    val nextItems = outputItemsReg + 1.U
    val expectedItems = headerReg.sampleCount
    val lengthFailure =
      nextItems > expectedItems ||
        (nextItems === expectedItems && !io.out.bits.frameEnd) ||
        (io.out.bits.frameEnd && nextItems =/= expectedItems)

    outputItemsReg := nextItems
    when(lengthFailure) {
      terminate(
        StreamStatus.LengthMismatch,
        inputBytesReg,
        nextItems,
        decodedBlocksReg
      )
    }.elsewhen(io.out.bits.frameEnd) {
      terminate(
        StreamStatus.Success,
        inputBytesReg,
        nextItems,
        decodedBlocksReg
      )
    }
  }

  val childError =
    headerParser.io.error.valid ||
      rawParser.io.error.valid ||
      blockParser.io.error.valid
  when(activeReg && childError) {
    terminate(
      Mux(
        headerParser.io.error.valid,
        headerParser.io.error.bits,
        Mux(
          rawParser.io.error.valid,
          rawParser.io.error.bits,
          blockParser.io.error.bits
        )
      ),
      inputBytesReg,
      outputItemsReg,
      decodedBlocksReg
    )
  }
}

object EmitBlockForBitpackDecompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockForBitpackDecompressor(
      sampleBits = 16,
      maxFrameSamples = 4096,
      blockSize = 64,
      inBytes = 4
    ),
    Array("--target-dir", "build/block_for_bitpack_decompressor_uint16")
  )
}

