/*
 * ReMoZ | peh | PredictiveEscapeFixedPayloadParserScheduled
 *
 * - Inputs: cfg (PredictiveEscapeHeader), in (ByteBeat).
 * - Outputs: out (DenseSideStoredFrame), error (StreamStatus).
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding.{FixedWidthDenseSideFrameUnpacker, LsbBitReservoirReader}
import modularhwcomp.protocol._

/**
  * Timing-oriented strict inverse of the PEH1 fixed payload byte grammar.
  *
  * The parser reuses the generic LSB reservoir to recover one seven-bit code
  * at a time. Escape cardinality and terminal padding are checked
  * incrementally, and unused vector entries are cleared incrementally before
  * the canonical frame is published. This removes the frame-wide unpacking,
  * population-count, and validation cone from the byte-stream boundary while
  * preserving exact bytes, malformed-stream rejection, and stall behavior.
  */
class PredictiveEscapeFixedPayloadParserScheduled(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)

  private val SampleBytes = sampleBits / 8
  private val MaxDenseBytes = (maxFrameSamples * 7 + 7) / 8
  private val MaxPayloadBytes =
    MaxDenseBytes + maxFrameSamples * SampleBytes
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val AddressBits = math.max(1, log2Ceil(maxFrameSamples))
  private val ByteCountBits = log2Ceil(MaxPayloadBytes + 1)
  private val SideByteBits = math.max(1, log2Ceil(SampleBytes))
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new DenseSideStoredFrame(
      7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits))
    val error = Valid(StreamStatus())
  })

  val resetReservoirReg = RegInit(false.B)
  resetReservoirReg := false.B
  private val reservoir = withReset(reset.asBool || resetReservoirReg) {
    Module(new LsbBitReservoirReader(maxReadBits = 7, wordBits = 8))
  }

  val Seq(
    sIdle,
    sDense,
    sDrainDense,
    sSide,
    sClearDense,
    sClearSide,
    sPublish
  ) = Enum(7)
  val stateReg = RegInit(sIdle)

  val headerReg = Reg(new PredictiveEscapeHeader)
  val denseRegs = Reg(Vec(maxFrameSamples, UInt(7.W)))
  val needsSideRegs = Reg(Vec(maxFrameSamples, Bool()))
  val sideRegs = Reg(Vec(maxFrameSamples, UInt(sampleBits.W)))

  val denseBytesReg = RegInit(0.U(ByteCountBits.W))
  val finalDenseValidBitsReg = RegInit(0.U(4.W))
  val byteCountReg = RegInit(0.U(ByteCountBits.W))
  val requestedCodesReg = RegInit(0.U(CountBits.W))
  val receivedCodesReg = RegInit(0.U(CountBits.W))
  val zeroCodeCountReg = RegInit(0.U(CountBits.W))
  val sideIndexReg = RegInit(0.U(AddressBits.W))
  val sideByteReg = RegInit(0.U(SideByteBits.W))
  val denseClearIndexReg = RegInit(0.U(CountBits.W))
  val sideClearIndexReg = RegInit(0.U(CountBits.W))
  val errorValidReg = RegInit(false.B)

  val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapePayloadChecks.fixedHeaderValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples)
    } else true.B

  val finalPayloadByte =
    byteCountReg + 1.U === headerReg.payloadByteCount
  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (byteCountReg === 0.U) ||
      io.in.bits.frameEnd =/= finalPayloadByte
  val finalDenseByte = byteCountReg + 1.U === denseBytesReg
  val rejectIncomingDense =
    stateReg === sDense && io.in.valid && markerMalformed

  reservoir.io.in.valid :=
    stateReg === sDense && io.in.valid && !markerMalformed
  reservoir.io.in.bits.data := io.in.bits.data(7, 0)
  reservoir.io.in.bits.validBits :=
    Mux(finalDenseByte, finalDenseValidBitsReg, 8.U)
  reservoir.io.in.bits.frameStart := byteCountReg === 0.U
  reservoir.io.in.bits.frameEnd := finalDenseByte

  val codesOutstanding =
    requestedCodesReg < headerReg.sampleCount(CountBits - 1, 0)
  val allCodesReceived =
    receivedCodesReg === headerReg.sampleCount(CountBits - 1, 0)
  val issueFinish = !codesOutstanding && allCodesReceived
  reservoir.io.request.valid :=
    (stateReg === sDense || stateReg === sDrainDense) &&
      !rejectIncomingDense && (codesOutstanding || issueFinish)
  reservoir.io.request.bits.bitCount := Mux(issueFinish, 0.U, 7.U)
  reservoir.io.request.bits.finishFrame := issueFinish
  reservoir.io.out.ready :=
    stateReg === sDense || stateReg === sDrainDense

  val sideInsertedByte =
    io.in.bits.data(7, 0).pad(sampleBits) << (sideByteReg << 3)

  io.cfg.ready := stateReg === sIdle
  io.in.ready := Mux(
    stateReg === sDense,
    Mux(markerMalformed, true.B, reservoir.io.in.ready),
    stateReg === sSide
  )
  io.out.valid := stateReg === sPublish
  io.out.bits.frameId := headerReg.frameId
  io.out.bits.denseCount :=
    headerReg.sampleCount(CountBits - 1, 0)
  io.out.bits.sideCount :=
    headerReg.sideCount(CountBits - 1, 0)
  io.out.bits.metadata :=
    PredictiveEscapePayloadChecks.metadataFromHeader(
      headerReg, maxFrameSamples)
  io.out.bits.denseData := denseRegs
  io.out.bits.denseNeedsSide := needsSideRegs
  io.out.bits.sideData := sideRegs
  io.error.valid := errorValidReg || reservoir.io.error.valid
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(headerValid) {
      val denseBitCount =
        io.cfg.bits.sampleCount.pad(ByteCountBits + 3) * 7.U
      val denseBytes = (denseBitCount + 7.U) >> 3
      val terminalBits = denseBitCount(2, 0)

      headerReg := io.cfg.bits
      denseBytesReg := denseBytes
      finalDenseValidBitsReg :=
        Mux(terminalBits === 0.U, 8.U, terminalBits)
      byteCountReg := 0.U
      requestedCodesReg := 0.U
      receivedCodesReg := 0.U
      zeroCodeCountReg := 0.U
      sideIndexReg := 0.U
      sideByteReg := 0.U
      stateReg := sDense
    }.otherwise {
      errorValidReg := true.B
    }
  }

  when(reservoir.io.request.fire && !issueFinish) {
    requestedCodesReg := requestedCodesReg + 1.U
  }

  when(reservoir.io.out.fire && !reservoir.io.out.bits.frameEnd) {
    val code = reservoir.io.out.bits.data(6, 0)
    denseRegs(receivedCodesReg(AddressBits - 1, 0)) := code
    needsSideRegs(receivedCodesReg(AddressBits - 1, 0)) := code === 0.U
    receivedCodesReg := receivedCodesReg + 1.U
    when(code === 0.U) {
      zeroCodeCountReg := zeroCodeCountReg + 1.U
    }
  }

  when(stateReg === sDense && io.in.fire) {
    when(markerMalformed) {
      byteCountReg := 0.U
      stateReg := sIdle
      resetReservoirReg := true.B
      errorValidReg := true.B
    }.otherwise {
      byteCountReg := byteCountReg + 1.U
      when(finalDenseByte) {
        stateReg := sDrainDense
      }
    }
  }

  when(reservoir.io.error.valid) {
    byteCountReg := 0.U
    stateReg := sIdle
    resetReservoirReg := true.B
  }

  when(
    (stateReg === sDense || stateReg === sDrainDense) &&
      reservoir.io.out.fire && reservoir.io.out.bits.frameEnd
  ) {
    when(zeroCodeCountReg =/= headerReg.sideCount(CountBits - 1, 0)) {
      byteCountReg := 0.U
      stateReg := sIdle
      errorValidReg := true.B
    }.elsewhen(headerReg.sideCount === 0.U) {
      denseClearIndexReg :=
        headerReg.sampleCount(CountBits - 1, 0)
      when(headerReg.sampleCount === maxFrameSamples.U) {
        stateReg := sPublish
      }.otherwise {
        stateReg := sClearDense
      }
    }.otherwise {
      sideIndexReg := 0.U
      sideByteReg := 0.U
      stateReg := sSide
    }
  }

  when(stateReg === sSide && io.in.fire) {
    when(markerMalformed) {
      byteCountReg := 0.U
      stateReg := sIdle
      errorValidReg := true.B
    }.otherwise {
      when(sideByteReg === 0.U) {
        sideRegs(sideIndexReg) :=
          io.in.bits.data(7, 0).pad(sampleBits)
      }.otherwise {
        sideRegs(sideIndexReg) :=
          sideRegs(sideIndexReg) |
            sideInsertedByte(sampleBits - 1, 0)
      }
      byteCountReg := byteCountReg + 1.U

      when(sideByteReg === (SampleBytes - 1).U) {
        sideByteReg := 0.U
        sideIndexReg := sideIndexReg + 1.U
      }.otherwise {
        sideByteReg := sideByteReg + 1.U
      }

      when(finalPayloadByte) {
        denseClearIndexReg :=
          headerReg.sampleCount(CountBits - 1, 0)
        when(headerReg.sampleCount === maxFrameSamples.U) {
          sideClearIndexReg :=
            headerReg.sideCount(CountBits - 1, 0)
          when(headerReg.sideCount === maxFrameSamples.U) {
            stateReg := sPublish
          }.otherwise {
            stateReg := sClearSide
          }
        }.otherwise {
          stateReg := sClearDense
        }
      }
    }
  }

  when(stateReg === sClearDense) {
    denseRegs(denseClearIndexReg(AddressBits - 1, 0)) := 0.U
    needsSideRegs(denseClearIndexReg(AddressBits - 1, 0)) := false.B
    when(denseClearIndexReg === (maxFrameSamples - 1).U) {
      sideClearIndexReg :=
        headerReg.sideCount(CountBits - 1, 0)
      when(headerReg.sideCount === maxFrameSamples.U) {
        stateReg := sPublish
      }.otherwise {
        stateReg := sClearSide
      }
    }.otherwise {
      denseClearIndexReg := denseClearIndexReg + 1.U
    }
  }

  when(stateReg === sClearSide) {
    sideRegs(sideClearIndexReg(AddressBits - 1, 0)) := 0.U
    when(sideClearIndexReg === (maxFrameSamples - 1).U) {
      stateReg := sPublish
    }.otherwise {
      sideClearIndexReg := sideClearIndexReg + 1.U
    }
  }

  when(io.out.fire) {
    stateReg := sIdle
  }
}

/**
  * Canonical fixed-payload boundary used by complete inverse pipelines.
  *
  * The reference option composes the original packed parser and generic
  * unpacker. The scheduled option emits the identical canonical record
  * directly and is selected only where its latency/resource tradeoff is
  * desired.
  */
class PredictiveEscapeFixedPayloadParserCanonical(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val validateHeaderInput: Boolean = true,
    val useScheduledParser: Boolean = false
) extends Module {
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new DenseSideStoredFrame(
      7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits))
    val error = Valid(StreamStatus())
  })

  if (useScheduledParser) {
    val parser = Module(new PredictiveEscapeFixedPayloadParserScheduled(
      sampleBits,
      signedData,
      maxFrameSamples,
      validateHeaderInput
    ))
    parser.io.cfg <> io.cfg
    parser.io.in <> io.in
    io.out <> parser.io.out
    io.error := parser.io.error
  } else {
    val parser = Module(new PredictiveEscapeFixedPayloadParser(
      sampleBits,
      signedData,
      maxFrameSamples,
      validateHeaderInput
    ))
    val unpacker = Module(new FixedWidthDenseSideFrameUnpacker(
      7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits))
    parser.io.cfg <> io.cfg
    parser.io.in <> io.in
    unpacker.io.in <> parser.io.out
    io.out <> unpacker.io.out
    io.error.valid := parser.io.error.valid || unpacker.io.error.valid
    io.error.bits := Mux(
      parser.io.error.valid,
      parser.io.error.bits,
      unpacker.io.error.bits
    )
  }
}

object EmitPredictiveEscapeFixedPayloadParserScheduledUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFixedPayloadParserScheduled(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_fixed_payload_parser_scheduled_u16"
    )
  )
}
