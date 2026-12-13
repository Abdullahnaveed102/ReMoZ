/*
 * ReMoZ | coding | RiceUnaryQuotientDecoder, RiceUnaryQuotientEncoder
 *
 * Serializes a bounded frame of Rice quotients as MSB-first unary fields.
 * - Definitions: RiceUnaryQuotientEncoder, RiceUnaryQuotientDecoder,
 *   EmitRiceUnaryQuotientEncoderUInt16B63K13.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes a bounded frame of Rice quotients as MSB-first unary fields.
  *
  * Quotient q is encoded as q zero bits followed by one.  The configured k is
  * carried and used to reject quotients that could not have arisen from an
  * n-bit mapped value.  It does not otherwise change the unary code.  Output
  * bits are fully stallable and a frame result reports the exact bit count.
  */
class RiceUnaryQuotientEncoder(
    val sampleBits: Int = 16,
    val maxCodes: Int = 63,
    val maxK: Int = 13,
    val frameIdBits: Int = 16
) extends Module {
  RiceFieldWidths.requireParameters(sampleBits, maxCodes, maxK, frameIdBits)

  private val CountBits = RiceFieldWidths.countBits(maxCodes)
  private val BitCountBits =
    RiceFieldWidths.unaryBitCountBits(sampleBits, maxCodes)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new RiceFieldFrameConfig(
      sampleBits, maxCodes, maxK, frameIdBits)))
    val in = Flipped(Decoupled(new CodeBeat(1, sampleBits)))
    val out = Decoupled(new EntropyBitBeat)
    val info = Decoupled(new RiceUnaryFrameInfo(
      sampleBits, maxCodes, maxK, frameIdBits))
    val error = Valid(StreamStatus())
  })

  private val configuredReg = RegInit(false.B)
  private val drainReg = RegInit(false.B)
  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val codeCountReg = Reg(UInt(CountBits.W))
  private val kReg = Reg(UInt(RiceFieldWidths.kBits(maxK).W))
  private val acceptedCodesReg = RegInit(0.U(CountBits.W))
  private val emittedBitsReg = RegInit(0.U(BitCountBits.W))
  private val zerosRemainingReg = RegInit(0.U(sampleBits.W))
  private val emittingReg = RegInit(false.B)
  private val currentFirstReg = RegInit(false.B)
  private val currentLastReg = RegInit(false.B)
  private val infoReg = Reg(new RiceUnaryFrameInfo(
    sampleBits, maxCodes, maxK, frameIdBits))
  private val infoValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := !configuredReg && !drainReg && !emittingReg && !infoValidReg
  io.in.ready := (configuredReg && !emittingReg && !infoValidReg) || drainReg
  io.out.valid := emittingReg
  io.out.bits.bit := zerosRemainingReg === 0.U
  io.out.bits.frameStart := currentFirstReg && emittedBitsReg === 0.U
  io.out.bits.frameEnd := currentLastReg && zerosRemainingReg === 0.U
  io.info.valid := infoValidReg
  io.info.bits := infoReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.info.fire) {
    infoValidReg := false.B
  }

  when(io.cfg.fire) {
    when(io.cfg.bits.codeCount === 0.U ||
        io.cfg.bits.codeCount > maxCodes.U ||
        io.cfg.bits.k > maxK.U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      configuredReg := true.B
      frameIdReg := io.cfg.bits.frameId
      codeCountReg := io.cfg.bits.codeCount
      kReg := io.cfg.bits.k
      acceptedCodesReg := 0.U
      emittedBitsReg := 0.U
    }
  }

  when(drainReg && io.in.fire && io.in.bits.frameEnd) {
    drainReg := false.B
  }

  when(configuredReg && !emittingReg && io.in.fire) {
    val first = acceptedCodesReg === 0.U
    val last = acceptedCodesReg + 1.U === codeCountReg
    val quotientLimit = ((BigInt(1) << sampleBits) - 1).U >> kReg
    val malformed = io.in.bits.nCodes =/= 1.U ||
      io.in.bits.frameStart =/= first ||
      io.in.bits.frameEnd =/= last
    val outsideDomain = io.in.bits.codes(0) > quotientLimit

    when(malformed || outsideDomain) {
      configuredReg := false.B
      emittingReg := false.B
      acceptedCodesReg := 0.U
      emittedBitsReg := 0.U
      errorValidReg := true.B
      errorStatusReg := Mux(
        outsideDomain,
        StreamStatus.ArithmeticOverflow,
        StreamStatus.ProtocolViolation)
      drainReg := !io.in.bits.frameEnd
    }.otherwise {
      zerosRemainingReg := io.in.bits.codes(0)
      currentFirstReg := first
      currentLastReg := last
      acceptedCodesReg := acceptedCodesReg + 1.U
      emittingReg := true.B
    }
  }

  when(io.out.fire) {
    val bitCountNext = emittedBitsReg + 1.U
    emittedBitsReg := bitCountNext
    when(zerosRemainingReg =/= 0.U) {
      zerosRemainingReg := zerosRemainingReg - 1.U
    }.otherwise {
      emittingReg := false.B
      when(currentLastReg) {
        configuredReg := false.B
        infoReg.frameId := frameIdReg
        infoReg.codeCount := codeCountReg
        infoReg.k := kReg
        infoReg.bitCount := bitCountNext
        infoValidReg := true.B
      }
    }
  }
}

/**
  * Recovers canonical quotient codes from an MSB-first unary bit frame.
  *
  * A terminating one publishes the accumulated zero count.  Configuration
  * supplies the exact quotient count and k-domain; early/late frame markers,
  * an unterminated run, and a quotient outside the n-bit mapped domain are
  * rejected before the affected output code is published.
  */
class RiceUnaryQuotientDecoder(
    val sampleBits: Int = 16,
    val maxCodes: Int = 63,
    val maxK: Int = 13,
    val frameIdBits: Int = 16
) extends Module {
  RiceFieldWidths.requireParameters(sampleBits, maxCodes, maxK, frameIdBits)

  private val CountBits = RiceFieldWidths.countBits(maxCodes)
  private val BitCountBits =
    RiceFieldWidths.unaryBitCountBits(sampleBits, maxCodes)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new RiceFieldFrameConfig(
      sampleBits, maxCodes, maxK, frameIdBits)))
    val in = Flipped(Decoupled(new EntropyBitBeat))
    val out = Decoupled(new CodeBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  private val configuredReg = RegInit(false.B)
  private val drainReg = RegInit(false.B)
  private val codeCountReg = Reg(UInt(CountBits.W))
  private val kReg = Reg(UInt(RiceFieldWidths.kBits(maxK).W))
  private val emittedCodesReg = RegInit(0.U(CountBits.W))
  private val acceptedBitsReg = RegInit(0.U(BitCountBits.W))
  private val quotientReg = RegInit(0.U(sampleBits.W))
  private val outReg = Reg(new CodeBeat(1, sampleBits))
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := !configuredReg && !drainReg && !outValidReg
  io.in.ready := (configuredReg && !outValidReg) || drainReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(io.cfg.bits.codeCount === 0.U ||
        io.cfg.bits.codeCount > maxCodes.U ||
        io.cfg.bits.k > maxK.U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      configuredReg := true.B
      codeCountReg := io.cfg.bits.codeCount
      kReg := io.cfg.bits.k
      emittedCodesReg := 0.U
      acceptedBitsReg := 0.U
      quotientReg := 0.U
    }
  }

  when(drainReg && io.in.fire && io.in.bits.frameEnd) {
    drainReg := false.B
  }

  when(configuredReg && io.in.fire) {
    val terminator = io.in.bits.bit
    val firstBit = acceptedBitsReg === 0.U
    val lastCode = emittedCodesReg + 1.U === codeCountReg
    val expectedEnd = terminator && lastCode
    val quotientLimit = ((BigInt(1) << sampleBits) - 1).U >> kReg
    val runOverflow = !terminator && quotientReg === quotientLimit
    val markerMalformed = io.in.bits.frameStart =/= firstBit ||
      io.in.bits.frameEnd =/= expectedEnd

    when(runOverflow || markerMalformed) {
      configuredReg := false.B
      outValidReg := false.B
      emittedCodesReg := 0.U
      acceptedBitsReg := 0.U
      quotientReg := 0.U
      errorValidReg := true.B
      errorStatusReg := Mux(
        runOverflow,
        StreamStatus.ArithmeticOverflow,
        StreamStatus.ProtocolViolation)
      drainReg := !io.in.bits.frameEnd
    }.otherwise {
      acceptedBitsReg := acceptedBitsReg + 1.U
      when(terminator) {
        outReg.codes(0) := quotientReg
        outReg.nCodes := 1.U
        outReg.frameStart := emittedCodesReg === 0.U
        outReg.frameEnd := lastCode
        outValidReg := true.B
        quotientReg := 0.U
      }.otherwise {
        quotientReg := quotientReg + 1.U
      }
    }
  }

  when(io.out.fire) {
    val emittedNext = emittedCodesReg + 1.U
    emittedCodesReg := emittedNext
    outValidReg := false.B
    when(emittedNext === codeCountReg) {
      configuredReg := false.B
      acceptedBitsReg := 0.U
    }
  }
}

object EmitRiceUnaryQuotientEncoderUInt16B63K13 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new RiceUnaryQuotientEncoder(16, 63, 13),
    Array("--target-dir", "build/rice_unary_quotient_encoder_uint16_b63_k13"))
}

object EmitRiceUnaryQuotientDecoderUInt16B63K13 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new RiceUnaryQuotientDecoder(16, 63, 13),
    Array("--target-dir", "build/rice_unary_quotient_decoder_uint16_b63_k13"))
}
