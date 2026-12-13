/*
 * ReMoZ | alp | AlpFp32FrameDecompressor4096
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.alp

import chisel3._
import chisel3.util._
import modularhwcomp.families.alp.{
  AlpFp32RowGroupSelection,
  AlpFp32SelectedValueDecoder,
  AlpFp32VectorPayloadUnmapper
}
import modularhwcomp.formats.alp.{
  AlpFp32FrameHeader,
  AlpFp32FrameHeaderParser,
  AlpFp32VectorPayloadParseConfig,
  AlpFp32VectorPayloadParserAddressed
}
import modularhwcomp.protocol._

/**
  * Complete inverse for the fixed 4,096-value ALP1 binary32 profile.
  *
  * The controller validates one external byte-frame envelope, parses the exact
  * ALP1 row-group header, and processes four 1,024-value vectors in order.
  * Each vector composes the addressed byte parser, the scheme-independent
  * payload unmapper, and the selected decimal/ALP-RD inverse arithmetic. The
  * parser publishes no atoms before a complete vector is canonical, so a
  * malformed vector cannot leak any sample from that vector.
  *
  * Vector records use local framing internally while the public SampleBeat
  * stream has one frameStart and one frameEnd for the full 4,096 samples.
  * Both known and marker-delimited compressed byte extents are supported.
  */
class AlpFp32FrameDecompressor4096(
    val moduleId: Int = 781,
    val useFusedRdBoundary: Boolean = false,
    val useStreamedRdBoundary: Boolean = false) extends Module {
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val FrameSamples = 4096
  private val VectorSamples = 1024
  private val VectorCount = 4

  private object State extends ChiselEnum {
    val idle, header, vectorConfig, vectorStream = Value
  }

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val result = Decoupled(new FrameResult(1))
  })

  private val stateReg = RegInit(State.idle)
  private val activeReg = RegInit(false.B)
  private val resetChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || resetChildrenReg

  private val headerParser = withReset(childReset) {
    Module(new AlpFp32FrameHeaderParser)
  }
  private val vectorParser = withReset(childReset) {
    Module(new AlpFp32VectorPayloadParserAddressed)
  }
  private val unmapper = withReset(childReset) {
    Module(new AlpFp32VectorPayloadUnmapper)
  }
  private val decoder = withReset(childReset) {
    Module(new AlpFp32SelectedValueDecoder(useFusedRdBoundary, useStreamedRdBoundary))
  }

  private val commandReg = Reg(new FrameCommand)
  private val headerReg = Reg(new AlpFp32FrameHeader)
  private val headerByteIndexReg = RegInit(0.U(6.W))
  private val headerSchemeRdReg = RegInit(false.B)
  private val vectorIndexReg = RegInit(0.U(2.W))
  private val vectorInputStartReg = RegInit(0.U(64.W))
  private val vectorOutputPositionReg = RegInit(0.U(10.W))
  private val vectorParseDoneReg = RegInit(false.B)
  private val vectorOutputDoneReg = RegInit(false.B)
  private val inputBytesReg = RegInit(0.U(64.W))
  private val inputEndedReg = RegInit(false.B)
  private val outputSamplesReg = RegInit(0.U(64.W))
  private val resultReg = Reg(new FrameResult(1))
  private val resultValidReg = RegInit(false.B)

  resetChildrenReg := false.B
  io.cfg.ready :=
    stateReg === State.idle && !activeReg && !resultValidReg &&
      !resetChildrenReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  private def finish(
      status: StreamStatus.Type,
      inputBytes: UInt,
      outputSamples: UInt,
      vectors: UInt): Unit = {
    activeReg := false.B
    stateReg := State.idle
    resetChildrenReg := true.B
    resultReg.frameId := commandReg.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytes
    resultReg.outputItems(0) := outputSamples
    resultReg.outputBytes(0) := outputSamples << 2
    resultReg.blockCount := vectors
    resultValidReg := true.B
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.sourceCountKnown &&
        io.cfg.bits.sourceItemCount === FrameSamples.U &&
        io.cfg.bits.elementBits === 32.U &&
        !io.cfg.bits.signedData &&
        io.cfg.bits.flags === 0.U &&
        (!io.cfg.bits.inputCountKnown ||
          io.cfg.bits.inputItemCount >= 16.U)

    commandReg := io.cfg.bits
    headerByteIndexReg := 0.U
    headerSchemeRdReg := false.B
    vectorIndexReg := 0.U
    vectorInputStartReg := 0.U
    vectorOutputPositionReg := 0.U
    vectorParseDoneReg := false.B
    vectorOutputDoneReg := false.B
    inputBytesReg := 0.U
    inputEndedReg := false.B
    outputSamplesReg := 0.U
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

  private val nextInputBytes = inputBytesReg + 1.U
  private val knownExpectedEnd =
    commandReg.inputCountKnown &&
      nextInputBytes === commandReg.inputItemCount
  private val physicalMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (inputBytesReg === 0.U) ||
      inputEndedReg ||
      (commandReg.inputCountKnown &&
        (inputBytesReg >= commandReg.inputItemCount ||
          io.in.bits.frameEnd =/= knownExpectedEnd))
  private val headerEnvelopeMalformed =
    physicalMalformed || io.in.bits.frameEnd

  private val headerFinalIndex = Mux(headerSchemeRdReg, 35.U, 15.U)
  headerParser.io.in.valid :=
    activeReg && stateReg === State.header && io.in.valid &&
      !headerEnvelopeMalformed
  headerParser.io.in.bits.data := io.in.bits.data
  headerParser.io.in.bits.nBytes := io.in.bits.nBytes
  headerParser.io.in.bits.frameStart := headerByteIndexReg === 0.U
  headerParser.io.in.bits.frameEnd :=
    headerByteIndexReg === headerFinalIndex
  headerParser.io.out.ready :=
    activeReg && stateReg === State.header

  vectorParser.io.cfg.valid :=
    activeReg && stateReg === State.vectorConfig
  vectorParser.io.cfg.bits.frameId := commandReg.frameId
  vectorParser.io.cfg.bits.vectorIndex := vectorIndexReg
  vectorParser.io.cfg.bits.schemeRd := headerReg.schemeRd
  vectorParser.io.cfg.bits.rightBitWidth := headerReg.rightBitWidth
  vectorParser.io.cfg.bits.leftBitWidth := headerReg.leftBitWidth
  vectorParser.io.cfg.bits.dictionarySize := headerReg.dictionarySize
  vectorParser.io.cfg.bits.dictionary := headerReg.dictionary
  vectorParser.io.cfg.bits.isValid := headerReg.isValid
  vectorParser.io.cfg.bits.inputFrameStart := false.B
  vectorParser.io.cfg.bits.inputFrameEnd :=
    vectorIndexReg === (VectorCount - 1).U

  vectorParser.io.in.valid :=
    activeReg && stateReg === State.vectorStream && io.in.valid &&
      !physicalMalformed
  vectorParser.io.in.bits := io.in.bits

  io.in.ready := Mux(
    !activeReg,
    false.B,
    Mux(
      stateReg === State.header,
      Mux(headerEnvelopeMalformed, true.B, headerParser.io.in.ready),
      Mux(
        stateReg === State.vectorStream,
        Mux(physicalMalformed, true.B, vectorParser.io.in.ready),
        false.B)))

  when(activeReg && io.in.fire &&
      (stateReg === State.header ||
        stateReg === State.vectorStream)) {
    when((stateReg === State.header && headerEnvelopeMalformed) ||
        (stateReg === State.vectorStream && physicalMalformed)) {
      finish(
        StreamStatus.MalformedStream,
        inputBytesReg + 1.U,
        outputSamplesReg,
        vectorIndexReg)
    }.otherwise {
      inputBytesReg := nextInputBytes
      when(io.in.bits.frameEnd) {
        inputEndedReg := true.B
      }
      when(stateReg === State.header) {
        when(headerByteIndexReg === 5.U) {
          headerSchemeRdReg := io.in.bits.data(0)
        }
        when(headerByteIndexReg =/= headerFinalIndex) {
          headerByteIndexReg := headerByteIndexReg + 1.U
        }
      }
    }
  }

  when(activeReg && stateReg === State.header &&
      headerParser.io.out.fire) {
    val parsed = headerParser.io.out.bits
    val exactProfile =
      parsed.isValid &&
        parsed.sampleCount === FrameSamples.U &&
        parsed.vectorCount === VectorCount.U
    when(exactProfile) {
      headerReg := parsed
      vectorIndexReg := 0.U
      stateReg := State.vectorConfig
    }.otherwise {
      finish(
        StreamStatus.MalformedStream,
        inputBytesReg,
        0.U,
        0.U)
    }
  }

  when(activeReg && stateReg === State.vectorConfig &&
      vectorParser.io.cfg.fire) {
    vectorInputStartReg := inputBytesReg
    vectorOutputPositionReg := 0.U
    vectorParseDoneReg := false.B
    vectorOutputDoneReg := false.B
    stateReg := State.vectorStream
  }

  private val descriptorForkReady =
    unmapper.io.cfg.ready && decoder.io.cfg.ready
  vectorParser.io.descriptor.ready :=
    activeReg && stateReg === State.vectorStream &&
      descriptorForkReady
  unmapper.io.cfg.valid :=
    activeReg && stateReg === State.vectorStream &&
      vectorParser.io.descriptor.valid && decoder.io.cfg.ready
  unmapper.io.cfg.bits :=
    vectorParser.io.descriptor.bits.metadata

  private val decoderSelection = Wire(new AlpFp32RowGroupSelection)
  decoderSelection.schemeRd :=
    vectorParser.io.descriptor.bits.metadata.schemeRd
  decoderSelection.factor :=
    vectorParser.io.descriptor.bits.metadata.factor
  decoderSelection.exponent :=
    vectorParser.io.descriptor.bits.metadata.exponent
  decoderSelection.rightBitWidth :=
    vectorParser.io.descriptor.bits.metadata.rightBitWidth
  decoderSelection.leftBitWidth :=
    vectorParser.io.descriptor.bits.metadata.leftBitWidth
  decoderSelection.dictionarySize :=
    vectorParser.io.descriptor.bits.metadata.dictionarySize
  decoderSelection.dictionary :=
    vectorParser.io.descriptor.bits.metadata.dictionary
  decoderSelection.sampledValues := 32.U
  decoderSelection.isValid :=
    vectorParser.io.descriptor.bits.metadata.isValid

  decoder.io.cfg.valid :=
    activeReg && stateReg === State.vectorStream &&
      vectorParser.io.descriptor.valid && unmapper.io.cfg.ready
  decoder.io.cfg.bits := decoderSelection

  unmapper.io.in <> vectorParser.io.out
  decoder.io.in <> unmapper.io.out

  private val localOutputCanonical =
    decoder.io.out.bits.isValid &&
      decoder.io.out.bits.frameStart ===
        (vectorOutputPositionReg === 0.U) &&
      decoder.io.out.bits.frameEnd ===
        (vectorOutputPositionReg === (VectorSamples - 1).U)
  private val childOutputMalformed =
    activeReg && stateReg === State.vectorStream &&
      decoder.io.out.valid && !localOutputCanonical

  io.out.valid :=
    activeReg && stateReg === State.vectorStream &&
      decoder.io.out.valid && localOutputCanonical
  io.out.bits.samples(0) := decoder.io.out.bits.storedBits
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := outputSamplesReg === 0.U
  io.out.bits.frameEnd :=
    outputSamplesReg === (FrameSamples - 1).U
  decoder.io.out.ready :=
    activeReg && stateReg === State.vectorStream &&
      Mux(childOutputMalformed, true.B, io.out.ready)

  private val outputEndFire =
    io.out.fire &&
      vectorOutputPositionReg === (VectorSamples - 1).U
  private val nextOutputSamples =
    outputSamplesReg + Mux(io.out.fire, 1.U, 0.U)
  when(activeReg && stateReg === State.vectorStream && io.out.fire) {
    outputSamplesReg := outputSamplesReg + 1.U
    when(vectorOutputPositionReg === (VectorSamples - 1).U) {
      vectorOutputDoneReg := true.B
    }.otherwise {
      vectorOutputPositionReg := vectorOutputPositionReg + 1.U
    }
  }

  vectorParser.io.result.ready :=
    activeReg && stateReg === State.vectorStream
  private val parserResultMatches =
    vectorParser.io.result.bits.frameId === commandReg.frameId &&
      vectorParser.io.result.bits.vectorIndex === vectorIndexReg &&
      vectorParser.io.result.bits.byteCount ===
        (inputBytesReg - vectorInputStartReg)
  private val successfulParseFire =
    vectorParser.io.result.fire &&
      vectorParser.io.result.bits.committed &&
      vectorParser.io.result.bits.status === StreamStatus.Success &&
      parserResultMatches
  when(activeReg && stateReg === State.vectorStream &&
      successfulParseFire) {
    vectorParseDoneReg := true.B
  }

  private val vectorComplete =
    (vectorParseDoneReg || successfulParseFire) &&
      (vectorOutputDoneReg || outputEndFire)
  private val completedVectorCount = vectorIndexReg.pad(32) + 1.U
  when(activeReg && stateReg === State.vectorStream) {
    when(vectorParser.io.result.fire && !successfulParseFire) {
      finish(
        Mux(
          vectorParser.io.result.bits.status === StreamStatus.Success,
          StreamStatus.InternalError,
          vectorParser.io.result.bits.status),
        inputBytesReg,
        nextOutputSamples,
        vectorIndexReg)
    }.elsewhen(childOutputMalformed || decoder.io.cfgError) {
      finish(
        StreamStatus.InternalError,
        inputBytesReg,
        nextOutputSamples,
        vectorIndexReg)
    }.elsewhen(vectorComplete) {
      when(vectorIndexReg === (VectorCount - 1).U) {
        val exactExtent =
          inputEndedReg &&
            (!commandReg.inputCountKnown ||
              inputBytesReg === commandReg.inputItemCount) &&
            nextOutputSamples === FrameSamples.U
        finish(
          Mux(
            exactExtent,
            StreamStatus.Success,
            StreamStatus.LengthMismatch),
          inputBytesReg,
          nextOutputSamples,
          Mux(exactExtent, completedVectorCount, vectorIndexReg))
      }.elsewhen(inputEndedReg) {
        finish(
          StreamStatus.LengthMismatch,
          inputBytesReg,
          nextOutputSamples,
          completedVectorCount)
      }.otherwise {
        vectorIndexReg := vectorIndexReg + 1.U
        stateReg := State.vectorConfig
      }
    }
  }

  when(activeReg && stateReg === State.header &&
      headerParser.io.error.valid) {
    finish(
      headerParser.io.error.bits,
      inputBytesReg,
      0.U,
      0.U)
  }
  when(activeReg && stateReg === State.vectorStream &&
      vectorParser.io.error.valid) {
    finish(
      vectorParser.io.error.bits,
      inputBytesReg,
      nextOutputSamples,
      vectorIndexReg)
  }
}

object EmitAlpFp32FrameDecompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32FrameDecompressor4096,
    Array("--target-dir", "build/alp_fp32_frame_decompressor_4096"))
}
