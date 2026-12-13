/*
 * ReMoZ | ccsds121 | CcsdsBasicBlockParser
 *
 * - Inputs: cfg (CcsdsBasicBlockParseConfig), in (EntropyBitBeat).
 * - Outputs: header, raw, unary, remainder, error.
 */

package modularhwcomp.formats.ccsds121

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Parses one exactly framed constrained CCSDS 121 Basic coding block.
  *
  * The four-bit option and uncoded reference are validated and published
  * before payload consumption resumes.  Raw values are reconstructed directly;
  * split payloads are separated into self-framed unary and remainder bit
  * streams for the generic Rice field decoders.  Option zero and split options
  * outside the elaborated subset are rejected and the enclosing physical block
  * is drained through frameEnd.
  *
  * This boundary validates the affected field but does not promise atomic
  * rollback of outputs published before a late fault.  A complete inverse must
  * buffer block results when frame-atomic external publication is required.
  */
class CcsdsBasicBlockParser(
    val sampleBits: Int = 16,
    val maxCodes: Int = 63,
    val maxK: Int = 13,
    val frameIdBits: Int = 16
) extends Module {
  CcsdsBasicBlockWidths.requireParameters(
    sampleBits, maxCodes, maxK, frameIdBits)

  private val CountBits = CcsdsBasicBlockWidths.countBits(maxCodes)
  private val KBits = RiceFieldWidths.kBits(maxK)
  private val HeaderIndexBits = math.max(1, log2Ceil(sampleBits))
  private val UnaryBitCountBits =
    RiceFieldWidths.unaryBitCountBits(sampleBits, maxCodes)
  private val RemainderBitCountBits =
    RiceFieldWidths.remainderBitCountBits(maxCodes, maxK)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new CcsdsBasicBlockParseConfig(
      maxCodes, frameIdBits)))
    val in = Flipped(Decoupled(new EntropyBitBeat))
    val header = Decoupled(new CcsdsBasicBlockHeader(
      sampleBits, maxCodes, maxK, frameIdBits))
    val raw = Decoupled(new CodeBeat(1, sampleBits))
    val unary = Decoupled(new EntropyBitBeat)
    val remainder = Decoupled(new EntropyBitBeat)
    val error = Valid(StreamStatus())
  })

  private object State extends ChiselEnum {
    val idle, option, reference, publishHeader, unary, remainder, raw,
        drain = Value
  }
  private val stateReg = RegInit(State.idle)
  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val codeCountReg = Reg(UInt(CountBits.W))

  private val optionAccumulatorReg = RegInit(0.U(4.W))
  private val optionBitIndexReg = RegInit(0.U(2.W))
  private val referenceAccumulatorReg = RegInit(0.U(sampleBits.W))
  private val referenceBitIndexReg =
    RegInit(0.U(HeaderIndexBits.W))
  private val rawModeReg = RegInit(false.B)
  private val kReg = RegInit(0.U(KBits.W))

  private val headerReg = Reg(new CcsdsBasicBlockHeader(
    sampleBits, maxCodes, maxK, frameIdBits))
  private val headerValidReg = RegInit(false.B)

  private val unaryFirstReg = RegInit(true.B)
  private val unaryCodeCountReg = RegInit(0.U(CountBits.W))
  private val unaryBitCountReg = RegInit(0.U(UnaryBitCountBits.W))
  private val remainderBitCountReg =
    RegInit(0.U(RemainderBitCountBits.W))

  private val rawAccumulatorReg = RegInit(0.U(sampleBits.W))
  private val rawBitIndexReg = RegInit(0.U(HeaderIndexBits.W))
  private val rawCodeCountReg = RegInit(0.U(CountBits.W))
  private val rawReg = Reg(new CodeBeat(1, sampleBits))
  private val rawValidReg = RegInit(false.B)

  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := stateReg === State.idle && !headerValidReg && !rawValidReg
  io.in.ready := false.B
  io.header.valid := headerValidReg
  io.header.bits := headerReg
  io.raw.valid := rawValidReg
  io.raw.bits := rawReg
  io.unary.valid := false.B
  io.unary.bits.bit := io.in.bits.bit
  io.unary.bits.frameStart := false.B
  io.unary.bits.frameEnd := false.B
  io.remainder.valid := false.B
  io.remainder.bits.bit := io.in.bits.bit
  io.remainder.bits.frameStart := false.B
  io.remainder.bits.frameEnd := false.B
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(io.cfg.bits.codeCount === 0.U ||
        io.cfg.bits.codeCount > maxCodes.U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      codeCountReg := io.cfg.bits.codeCount
      optionAccumulatorReg := 0.U
      optionBitIndexReg := 0.U
      referenceAccumulatorReg := 0.U
      referenceBitIndexReg := 0.U
      rawModeReg := false.B
      kReg := 0.U
      unaryFirstReg := true.B
      unaryCodeCountReg := 0.U
      unaryBitCountReg := 0.U
      remainderBitCountReg := 0.U
      rawAccumulatorReg := 0.U
      rawBitIndexReg := 0.U
      rawCodeCountReg := 0.U
      stateReg := State.option
    }
  }

  val optionMarkerMalformed =
    io.in.bits.frameStart =/= (optionBitIndexReg === 0.U) ||
      io.in.bits.frameEnd
  val referenceMarkerMalformed =
    io.in.bits.frameStart || io.in.bits.frameEnd

  val unaryLastCode = io.in.bits.bit &&
    unaryCodeCountReg + 1.U === codeCountReg
  val unaryBlockEnd = unaryLastCode && kReg === 0.U
  val unaryMarkerMalformed =
    io.in.bits.frameStart ||
      io.in.bits.frameEnd =/= unaryBlockEnd
  val unaryMaximumBits = codeCountReg << sampleBits
  val unaryCapacityExceeded =
    unaryBitCountReg +& 1.U >= unaryMaximumBits && !unaryLastCode
  val unaryInvalid =
    unaryMarkerMalformed || unaryCapacityExceeded

  val expectedRemainderBits = codeCountReg * kReg
  val remainderLastBit =
    remainderBitCountReg + 1.U === expectedRemainderBits
  val remainderMarkerMalformed =
    io.in.bits.frameStart ||
      io.in.bits.frameEnd =/= remainderLastBit

  val rawCompletesCode = rawBitIndexReg === (sampleBits - 1).U
  val rawLastCode = rawCodeCountReg + 1.U === codeCountReg
  val rawBlockEnd = rawCompletesCode && rawLastCode
  val rawMarkerMalformed =
    io.in.bits.frameStart ||
      io.in.bits.frameEnd =/= rawBlockEnd

  switch(stateReg) {
    is(State.option) {
      io.in.ready := true.B
    }
    is(State.reference) {
      io.in.ready := true.B
    }
    is(State.publishHeader) {
      // Input is intentionally stopped until the parent can configure the
      // selected raw or Rice payload path from this retained header.
    }
    is(State.unary) {
      io.unary.valid := io.in.valid && !unaryInvalid
      io.unary.bits.frameStart := unaryFirstReg
      io.unary.bits.frameEnd := unaryLastCode
      io.in.ready := Mux(
        io.in.valid && unaryInvalid, true.B, io.unary.ready)
    }
    is(State.remainder) {
      io.remainder.valid := io.in.valid && !remainderMarkerMalformed
      io.remainder.bits.frameStart := remainderBitCountReg === 0.U
      io.remainder.bits.frameEnd := remainderLastBit
      io.in.ready := Mux(
        io.in.valid && remainderMarkerMalformed, true.B, io.remainder.ready)
    }
    is(State.raw) {
      io.in.ready := !rawValidReg
    }
    is(State.drain) {
      io.in.ready := true.B
    }
  }

  when(stateReg === State.option && io.in.fire) {
    when(optionMarkerMalformed) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      stateReg := Mux(io.in.bits.frameEnd, State.idle, State.drain)
    }.otherwise {
      val optionNext =
        Cat(optionAccumulatorReg(2, 0), io.in.bits.bit)
      optionAccumulatorReg := optionNext
      when(optionBitIndexReg === 3.U) {
        optionBitIndexReg := 0.U
        when(optionNext === 0.U ||
            (optionNext =/= 15.U && optionNext > (maxK + 1).U)) {
          errorValidReg := true.B
          errorStatusReg := StreamStatus.UnsupportedConfig
          stateReg := State.drain
        }.otherwise {
          rawModeReg := optionNext === 15.U
          kReg := Mux(optionNext === 15.U, 0.U, optionNext - 1.U)
          referenceAccumulatorReg := 0.U
          referenceBitIndexReg := 0.U
          stateReg := State.reference
        }
      }.otherwise {
        optionBitIndexReg := optionBitIndexReg + 1.U
      }
    }
  }

  when(stateReg === State.reference && io.in.fire) {
    when(referenceMarkerMalformed) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      stateReg := Mux(io.in.bits.frameEnd, State.idle, State.drain)
    }.otherwise {
      val referenceNext =
        Cat(referenceAccumulatorReg(sampleBits - 2, 0), io.in.bits.bit)
      referenceAccumulatorReg := referenceNext
      when(referenceBitIndexReg === (sampleBits - 1).U) {
        headerReg.frameId := frameIdReg
        headerReg.codeCount := codeCountReg
        headerReg.raw := rawModeReg
        headerReg.k := kReg
        headerReg.reference := referenceNext
        headerValidReg := true.B
        stateReg := State.publishHeader
      }.otherwise {
        referenceBitIndexReg := referenceBitIndexReg + 1.U
      }
    }
  }

  when(io.header.fire) {
    headerValidReg := false.B
    unaryFirstReg := true.B
    unaryCodeCountReg := 0.U
    unaryBitCountReg := 0.U
    remainderBitCountReg := 0.U
    rawAccumulatorReg := 0.U
    rawBitIndexReg := 0.U
    rawCodeCountReg := 0.U
    stateReg := Mux(rawModeReg, State.raw, State.unary)
  }

  when(stateReg === State.unary &&
      io.in.fire && unaryInvalid) {
    errorValidReg := true.B
    errorStatusReg := Mux(
      unaryCapacityExceeded,
      StreamStatus.CapacityExceeded,
      StreamStatus.ProtocolViolation)
    stateReg := Mux(io.in.bits.frameEnd, State.idle, State.drain)
  }
  when(io.unary.fire) {
    unaryFirstReg := false.B
    unaryBitCountReg := unaryBitCountReg + 1.U
    when(io.in.bits.bit) {
      unaryCodeCountReg := unaryCodeCountReg + 1.U
    }
    when(unaryLastCode) {
      when(kReg === 0.U) {
        stateReg := State.idle
      }.otherwise {
        remainderBitCountReg := 0.U
        stateReg := State.remainder
      }
    }
  }

  when(stateReg === State.remainder &&
      io.in.fire && remainderMarkerMalformed) {
    errorValidReg := true.B
    errorStatusReg := StreamStatus.ProtocolViolation
    stateReg := Mux(io.in.bits.frameEnd, State.idle, State.drain)
  }
  when(io.remainder.fire) {
    remainderBitCountReg := remainderBitCountReg + 1.U
    when(remainderLastBit) {
      stateReg := State.idle
    }
  }

  when(stateReg === State.raw && io.in.fire) {
    when(rawMarkerMalformed) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      stateReg := Mux(io.in.bits.frameEnd, State.idle, State.drain)
      rawAccumulatorReg := 0.U
      rawBitIndexReg := 0.U
      rawCodeCountReg := 0.U
    }.otherwise {
      val rawNext =
        Cat(rawAccumulatorReg(sampleBits - 2, 0), io.in.bits.bit)
      rawAccumulatorReg := rawNext
      when(rawCompletesCode) {
        rawReg.codes(0) := rawNext
        rawReg.nCodes := 1.U
        rawReg.frameStart := rawCodeCountReg === 0.U
        rawReg.frameEnd := rawLastCode
        rawValidReg := true.B
        rawAccumulatorReg := 0.U
        rawBitIndexReg := 0.U
      }.otherwise {
        rawBitIndexReg := rawBitIndexReg + 1.U
      }
    }
  }

  when(io.raw.fire) {
    rawValidReg := false.B
    rawCodeCountReg := rawCodeCountReg + 1.U
    when(io.raw.bits.frameEnd) {
      stateReg := State.idle
    }
  }

  when(stateReg === State.drain && io.in.fire && io.in.bits.frameEnd) {
    stateReg := State.idle
  }
}

object EmitCcsdsBasicBlockParserUInt16B63K13 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new CcsdsBasicBlockParser(16, 63, 13),
    Array("--target-dir", "build/ccsds_basic_block_parser_uint16_b63_k13"))
}
