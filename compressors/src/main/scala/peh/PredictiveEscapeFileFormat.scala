/*
 * ReMoZ | peh | PredictiveEscapeFileFormat
 *
 * Joins one validated PEH1 header and exactly one selected payload section.
 * - Method: abort.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Joins one validated PEH1 header and exactly one selected payload section.
  *
  * The selected configuration output must be accepted before the first header
  * byte can leave. This lets the matching payload serializer reserve the same
  * header without duplicating selection logic. Header and payload children use
  * section-local markers; this boundary replaces them with one global file
  * start on byte zero and one global file end on the final payload byte.
  *
  * Public instances validate both header arithmetic and payload markers.
  * A closed complete-compressor composition may opt into trusted internal
  * producers after the same byte contract has been verified end to end.
  */
class PredictiveEscapeFileAssembler(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val validateHeaderInput: Boolean = true,
    val validatePayloadMarkers: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)

  val io = IO(new Bundle {
    val header = Flipped(Decoupled(new PredictiveEscapeHeader))
    val rawConfig = Decoupled(new PredictiveEscapeHeader)
    val fixedConfig = Decoupled(new PredictiveEscapeHeader)
    val huffmanConfig = Decoupled(new PredictiveEscapeHeader)
    val raw = Flipped(Decoupled(new ByteBeat(1)))
    val fixed = Flipped(Decoupled(new ByteBeat(1)))
    val huffman = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val abortChildReg = RegInit(false.B)
  abortChildReg := false.B
  val childReset = reset.asBool || abortChildReg
  private val headerSerializer = withReset(childReset) {
    Module(new PredictiveEscapeHeaderSerializer(
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits,
      validateInput = validateHeaderInput
    ))
  }

  val sIdle :: sLaunch :: sHeader :: sPayload :: Nil = Enum(4)
  val stateReg = RegInit(sIdle)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val headerLaunchPendingReg = RegInit(false.B)
  val configPendingReg = RegInit(false.B)
  val payloadByteIndexReg =
    if (validatePayloadMarkers) Some(RegInit(0.U(32.W)))
    else None
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  val incomingHeaderValid =
    if (validateHeaderInput) {
      PredictiveEscapeHeaderChecks.valid(
        io.header.bits,
        sampleBits,
        signedData,
        maxFrameSamples,
        maxCodeEntries,
        maxCodeBits
      )
    } else true.B

  io.header.ready := stateReg === sIdle && !abortChildReg
  io.rawConfig.valid := stateReg === sLaunch && configPendingReg &&
    headerReg.mode === PredictiveEscapeMode.raw
  io.fixedConfig.valid := stateReg === sLaunch && configPendingReg &&
    headerReg.mode === PredictiveEscapeMode.fixed
  io.huffmanConfig.valid := stateReg === sLaunch && configPendingReg &&
    headerReg.mode === PredictiveEscapeMode.huffman
  io.rawConfig.bits := headerReg
  io.fixedConfig.bits := headerReg
  io.huffmanConfig.bits := headerReg

  headerSerializer.io.in.valid :=
    stateReg === sLaunch && headerLaunchPendingReg
  headerSerializer.io.in.bits := headerReg
  headerSerializer.io.out.ready := stateReg === sHeader && io.out.ready

  val selectedConfigFire =
    io.rawConfig.fire || io.fixedConfig.fire || io.huffmanConfig.fire
  val headerLaunchComplete =
    !headerLaunchPendingReg || headerSerializer.io.in.fire
  val configLaunchComplete = !configPendingReg || selectedConfigFire

  val payloadValid = WireDefault(false.B)
  val payloadBits = WireDefault(0.U.asTypeOf(new ByteBeat(1)))
  switch(headerReg.mode) {
    is(PredictiveEscapeMode.raw) {
      payloadValid := io.raw.valid
      payloadBits := io.raw.bits
    }
    is(PredictiveEscapeMode.fixed) {
      payloadValid := io.fixed.valid
      payloadBits := io.fixed.bits
    }
    is(PredictiveEscapeMode.huffman) {
      payloadValid := io.huffman.valid
      payloadBits := io.huffman.bits
    }
  }

  val payloadFinal =
    if (validatePayloadMarkers) {
      payloadByteIndexReg.get + 1.U === headerReg.payloadByteCount
    } else payloadBits.frameEnd
  val payloadMarkerMalformed =
    if (validatePayloadMarkers) {
      payloadBits.nBytes =/= 1.U ||
        payloadBits.frameStart =/= (payloadByteIndexReg.get === 0.U) ||
        payloadBits.frameEnd =/= payloadFinal
    } else false.B
  val selectedPayloadReady = stateReg === sPayload &&
    Mux(payloadMarkerMalformed, true.B, io.out.ready)

  io.raw.ready := selectedPayloadReady &&
    headerReg.mode === PredictiveEscapeMode.raw
  io.fixed.ready := selectedPayloadReady &&
    headerReg.mode === PredictiveEscapeMode.fixed
  io.huffman.ready := selectedPayloadReady &&
    headerReg.mode === PredictiveEscapeMode.huffman

  io.out.valid := false.B
  io.out.bits := 0.U.asTypeOf(new ByteBeat(1))
  when(stateReg === sHeader) {
    io.out.valid := headerSerializer.io.out.valid
    io.out.bits.data := headerSerializer.io.out.bits.data
    io.out.bits.nBytes := 1.U
    io.out.bits.frameStart := headerSerializer.io.out.bits.frameStart
    io.out.bits.frameEnd := false.B
  }.elsewhen(stateReg === sPayload) {
    io.out.valid := payloadValid && !payloadMarkerMalformed
    io.out.bits.data := payloadBits.data
    io.out.bits.nBytes := 1.U
    io.out.bits.frameStart := false.B
    io.out.bits.frameEnd := payloadFinal
  }

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  def abort(status: StreamStatus.Type): Unit = {
    stateReg := sIdle
    headerLaunchPendingReg := false.B
    configPendingReg := false.B
    payloadByteIndexReg.foreach(_ := 0.U)
    abortChildReg := true.B
    errorValidReg := true.B
    errorStatusReg := status
  }

  when(io.header.fire) {
    when(incomingHeaderValid) {
      headerReg := io.header.bits
      headerLaunchPendingReg := true.B
      configPendingReg := true.B
      payloadByteIndexReg.foreach(_ := 0.U)
      stateReg := sLaunch
    }.otherwise {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(headerSerializer.io.in.fire) {
    headerLaunchPendingReg := false.B
  }
  when(selectedConfigFire) {
    configPendingReg := false.B
  }
  when(stateReg === sLaunch &&
      headerLaunchComplete && configLaunchComplete) {
    stateReg := sHeader
  }

  when(headerSerializer.io.done && stateReg === sHeader) {
    payloadByteIndexReg.foreach(_ := 0.U)
    stateReg := sPayload
  }

  if (validatePayloadMarkers) {
    when(stateReg === sPayload && payloadValid && payloadMarkerMalformed &&
        selectedPayloadReady) {
      abort(StreamStatus.ProtocolViolation)
    }.elsewhen(stateReg === sPayload && io.out.fire) {
      when(payloadFinal) {
        stateReg := sIdle
        payloadByteIndexReg.get := 0.U
      }.otherwise {
        payloadByteIndexReg.get := payloadByteIndexReg.get + 1.U
      }
    }
  } else {
    when(stateReg === sPayload && io.out.fire &&
        payloadBits.frameEnd) {
      stateReg := sIdle
    }
  }

  when(headerSerializer.io.error.valid) {
    abort(headerSerializer.io.error.bits)
  }
}

/**
  * Splits one globally framed PEH1 file into a header and its selected payload.
  *
  * The header is fully validated before any payload byte can be released. Only
  * the selected configuration and byte stream become valid. The global file
  * markers are checked against the declared payload length and replaced with
  * section-local markers expected by the exact payload parsers.
  */
class PredictiveEscapeFileRouter(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)

  private val HeaderBytes = 40
  private val SampleBytes = sampleBits / 8
  private val MaxRawPayloadBytes = maxFrameSamples * SampleBytes
  private val MaxFixedPayloadBytes =
    (maxFrameSamples * 7 + 7) / 8 + maxFrameSamples * SampleBytes
  private val MaxHuffmanPayloadBytes =
    (3 * maxCodeEntries - 1) +
      (maxFrameSamples * maxCodeBits + 7) / 8 +
      maxFrameSamples * SampleBytes
  private val MaxPayloadBytes =
    Seq(
      MaxRawPayloadBytes,
      MaxFixedPayloadBytes,
      MaxHuffmanPayloadBytes
    ).max
  private val PayloadCountBits =
    math.max(1, log2Ceil(MaxPayloadBytes + 1))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val rawConfig = Decoupled(new PredictiveEscapeHeader)
    val fixedConfig = Decoupled(new PredictiveEscapeHeader)
    val huffmanConfig = Decoupled(new PredictiveEscapeHeader)
    val raw = Decoupled(new ByteBeat(1))
    val fixed = Decoupled(new ByteBeat(1))
    val huffman = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val abortChildReg = RegInit(false.B)
  abortChildReg := false.B
  val childReset = reset.asBool || abortChildReg
  private val headerParser = withReset(childReset) {
    Module(new PredictiveEscapeHeaderParser(
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits
    ))
  }

  val sHeader :: sAwaitHeader :: sConfig :: sPayload :: Nil = Enum(4)
  val stateReg = RegInit(sHeader)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val headerByteIndexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))
  // The strict header bounds the payload, so the router carries only the
  // address bits that this elaborated codec can actually reach.
  val payloadByteIndexReg = RegInit(0.U(PayloadCountBits.W))
  val errorValidReg = RegInit(false.B)

  val headerLocalBeat = Wire(new ByteBeat(1))
  headerLocalBeat.data := io.in.bits.data
  headerLocalBeat.nBytes := 1.U
  headerLocalBeat.frameStart := headerByteIndexReg === 0.U
  headerLocalBeat.frameEnd :=
    headerByteIndexReg === (HeaderBytes - 1).U

  val headerGlobalMarkerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (headerByteIndexReg === 0.U) ||
      io.in.bits.frameEnd

  headerParser.io.in.valid := stateReg === sHeader && io.in.valid &&
    !headerGlobalMarkerMalformed && !abortChildReg
  headerParser.io.in.bits := headerLocalBeat
  headerParser.io.out.ready := stateReg === sAwaitHeader

  io.rawConfig.valid := stateReg === sConfig &&
    headerReg.mode === PredictiveEscapeMode.raw
  io.fixedConfig.valid := stateReg === sConfig &&
    headerReg.mode === PredictiveEscapeMode.fixed
  io.huffmanConfig.valid := stateReg === sConfig &&
    headerReg.mode === PredictiveEscapeMode.huffman
  io.rawConfig.bits := headerReg
  io.fixedConfig.bits := headerReg
  io.huffmanConfig.bits := headerReg
  val selectedConfigFire =
    io.rawConfig.fire || io.fixedConfig.fire || io.huffmanConfig.fire

  val payloadFinal =
    payloadByteIndexReg + 1.U === headerReg.payloadByteCount
  val payloadGlobalMarkerMalformed =
    io.in.bits.nBytes =/= 1.U || io.in.bits.frameStart ||
      io.in.bits.frameEnd =/= payloadFinal

  val payloadLocalBeat = Wire(new ByteBeat(1))
  payloadLocalBeat.data := io.in.bits.data
  payloadLocalBeat.nBytes := 1.U
  payloadLocalBeat.frameStart := payloadByteIndexReg === 0.U
  payloadLocalBeat.frameEnd := payloadFinal

  io.raw.valid := stateReg === sPayload && io.in.valid &&
    !payloadGlobalMarkerMalformed &&
    headerReg.mode === PredictiveEscapeMode.raw
  io.fixed.valid := stateReg === sPayload && io.in.valid &&
    !payloadGlobalMarkerMalformed &&
    headerReg.mode === PredictiveEscapeMode.fixed
  io.huffman.valid := stateReg === sPayload && io.in.valid &&
    !payloadGlobalMarkerMalformed &&
    headerReg.mode === PredictiveEscapeMode.huffman
  io.raw.bits := payloadLocalBeat
  io.fixed.bits := payloadLocalBeat
  io.huffman.bits := payloadLocalBeat

  val selectedPayloadReady = MuxLookup(
    headerReg.mode,
    false.B,
    Seq(
      PredictiveEscapeMode.raw -> io.raw.ready,
      PredictiveEscapeMode.fixed -> io.fixed.ready,
      PredictiveEscapeMode.huffman -> io.huffman.ready
    )
  )

  io.in.ready := MuxCase(false.B, Seq(
    (stateReg === sHeader && !abortChildReg) ->
      Mux(headerGlobalMarkerMalformed, true.B, headerParser.io.in.ready),
    (stateReg === sPayload && !abortChildReg) ->
      Mux(payloadGlobalMarkerMalformed, true.B, selectedPayloadReady)
  ))

  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  def abort(): Unit = {
    stateReg := sHeader
    headerByteIndexReg := 0.U
    payloadByteIndexReg := 0.U
    abortChildReg := true.B
    errorValidReg := true.B
  }

  when(stateReg === sHeader && io.in.fire) {
    when(headerGlobalMarkerMalformed) {
      abort()
    }.otherwise {
      when(headerByteIndexReg === (HeaderBytes - 1).U) {
        headerByteIndexReg := 0.U
        stateReg := sAwaitHeader
      }.otherwise {
        headerByteIndexReg := headerByteIndexReg + 1.U
      }
    }
  }

  when(headerParser.io.out.fire) {
    headerReg := headerParser.io.out.bits
    payloadByteIndexReg := 0.U
    stateReg := sConfig
  }

  when(selectedConfigFire) {
    stateReg := sPayload
  }

  when(stateReg === sPayload && io.in.fire) {
    when(payloadGlobalMarkerMalformed) {
      abort()
    }.elsewhen(payloadFinal) {
      payloadByteIndexReg := 0.U
      stateReg := sHeader
    }.otherwise {
      payloadByteIndexReg := payloadByteIndexReg + 1.U
    }
  }

  when(headerParser.io.error.valid) {
    abort()
  }
}

object EmitPredictiveEscapeFileAssemblerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFileAssembler(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    ),
    Array("--target-dir", "build/predictive_escape_file_assembler_u16")
  )
}

object EmitPredictiveEscapeFileRouterUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFileRouter(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    ),
    Array("--target-dir", "build/predictive_escape_file_router_u16")
  )
}
