/*
 * ReMoZ | coding | RiceFixedRemainderDecoder, RiceFixedRemainderEncoder
 *
 * Encode and decode Rice remainders as k-bit fields, most significant bit first.
 * - At k = 0 the encoder checks for zeros but emits no payload bits.
 * - The decoder uses the configured count to restore those zeros.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes canonical Rice remainders as fixed-k MSB-first fields.
  *
  * Each input must be less than 2^k.  For k=0 the only canonical input is
  * zero: the frame is consumed and validated, no bit transfer is produced,
  * and metadata explicitly reports a zero-bit payload.
  */
class RiceFixedRemainderEncoder(
    val sampleBits: Int = 16,
    val maxCodes: Int = 63,
    val maxK: Int = 13,
    val frameIdBits: Int = 16
) extends Module {
  RiceFieldWidths.requireParameters(sampleBits, maxCodes, maxK, frameIdBits)

  private val CountBits = RiceFieldWidths.countBits(maxCodes)
  private val BitCountBits =
    RiceFieldWidths.remainderBitCountBits(maxCodes, maxK)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new RiceFieldFrameConfig(
      sampleBits, maxCodes, maxK, frameIdBits)))
    val in = Flipped(Decoupled(new CodeBeat(1, sampleBits)))
    val out = Decoupled(new EntropyBitBeat)
    val info = Decoupled(new RiceRemainderFrameInfo(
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
  private val remainderReg = RegInit(0.U(sampleBits.W))
  private val bitsEmittedInCodeReg = RegInit(0.U(
    RiceFieldWidths.kBits(maxK).W))
  private val emittingReg = RegInit(false.B)
  private val currentFirstReg = RegInit(false.B)
  private val currentLastReg = RegInit(false.B)
  private val infoReg = Reg(new RiceRemainderFrameInfo(
    sampleBits, maxCodes, maxK, frameIdBits))
  private val infoValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := !configuredReg && !drainReg && !emittingReg && !infoValidReg
  io.in.ready := (configuredReg && !emittingReg && !infoValidReg) || drainReg
  io.out.valid := emittingReg
  io.out.bits.bit := remainderReg(kReg - 1.U - bitsEmittedInCodeReg)
  io.out.bits.frameStart := currentFirstReg && bitsEmittedInCodeReg === 0.U
  io.out.bits.frameEnd := currentLastReg &&
    bitsEmittedInCodeReg + 1.U === kReg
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
      bitsEmittedInCodeReg := 0.U
    }
  }

  when(drainReg && io.in.fire && io.in.bits.frameEnd) {
    drainReg := false.B
  }

  when(configuredReg && !emittingReg && io.in.fire) {
    val first = acceptedCodesReg === 0.U
    val last = acceptedCodesReg + 1.U === codeCountReg
    val remainderLimit = (1.U((sampleBits + 1).W) << kReg) - 1.U
    val malformed = io.in.bits.nCodes =/= 1.U ||
      io.in.bits.frameStart =/= first ||
      io.in.bits.frameEnd =/= last
    val outsideDomain = io.in.bits.codes(0) > remainderLimit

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
      val acceptedNext = acceptedCodesReg + 1.U
      acceptedCodesReg := acceptedNext
      when(kReg === 0.U) {
        when(last) {
          configuredReg := false.B
          infoReg.frameId := frameIdReg
          infoReg.codeCount := codeCountReg
          infoReg.k := 0.U
          infoReg.bitCount := 0.U
          infoValidReg := true.B
        }
      }.otherwise {
        remainderReg := io.in.bits.codes(0)
        bitsEmittedInCodeReg := 0.U
        currentFirstReg := first
        currentLastReg := last
        emittingReg := true.B
      }
    }
  }

  when(io.out.fire) {
    val bitCountNext = emittedBitsReg + 1.U
    emittedBitsReg := bitCountNext
    when(bitsEmittedInCodeReg + 1.U === kReg) {
      emittingReg := false.B
      bitsEmittedInCodeReg := 0.U
      when(currentLastReg) {
        configuredReg := false.B
        infoReg.frameId := frameIdReg
        infoReg.codeCount := codeCountReg
        infoReg.k := kReg
        infoReg.bitCount := bitCountNext
        infoValidReg := true.B
      }
    }.otherwise {
      bitsEmittedInCodeReg := bitsEmittedInCodeReg + 1.U
    }
  }
}

/**
  * Recovers fixed-k Rice remainders from an exact MSB-first bit frame.
  *
  * For k=0 no physical input frame exists; the configured number of canonical
  * zero remainders is generated directly.  For k>0 every kth accepted bit
  * publishes one right-justified remainder with exact output framing.
  */
class RiceFixedRemainderDecoder(
    val sampleBits: Int = 16,
    val maxCodes: Int = 63,
    val maxK: Int = 13,
    val frameIdBits: Int = 16
) extends Module {
  RiceFieldWidths.requireParameters(sampleBits, maxCodes, maxK, frameIdBits)

  private val CountBits = RiceFieldWidths.countBits(maxCodes)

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
  private val acceptedBitsReg = RegInit(0.U(
    RiceFieldWidths.remainderBitCountBits(maxCodes, maxK).W))
  private val bitsInCodeReg = RegInit(0.U(RiceFieldWidths.kBits(maxK).W))
  private val remainderReg = RegInit(0.U(sampleBits.W))
  private val outReg = Reg(new CodeBeat(1, sampleBits))
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := !configuredReg && !drainReg && !outValidReg
  io.in.ready := (configuredReg && kReg =/= 0.U && !outValidReg) || drainReg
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
      bitsInCodeReg := 0.U
      remainderReg := 0.U
    }
  }

  when(drainReg && io.in.fire && io.in.bits.frameEnd) {
    drainReg := false.B
  }

  when(configuredReg && kReg === 0.U && !outValidReg) {
    outReg.codes(0) := 0.U
    outReg.nCodes := 1.U
    outReg.frameStart := emittedCodesReg === 0.U
    outReg.frameEnd := emittedCodesReg + 1.U === codeCountReg
    outValidReg := true.B
  }

  when(configuredReg && kReg =/= 0.U && io.in.fire) {
    val firstBit = acceptedBitsReg === 0.U
    val completesCode = bitsInCodeReg + 1.U === kReg
    val lastCode = emittedCodesReg + 1.U === codeCountReg
    val expectedEnd = completesCode && lastCode
    val markerMalformed = io.in.bits.frameStart =/= firstBit ||
      io.in.bits.frameEnd =/= expectedEnd
    val assembled = (remainderReg << 1) | io.in.bits.bit.asUInt

    when(markerMalformed) {
      configuredReg := false.B
      outValidReg := false.B
      emittedCodesReg := 0.U
      acceptedBitsReg := 0.U
      bitsInCodeReg := 0.U
      remainderReg := 0.U
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      drainReg := !io.in.bits.frameEnd
    }.otherwise {
      acceptedBitsReg := acceptedBitsReg + 1.U
      when(completesCode) {
        outReg.codes(0) := assembled
        outReg.nCodes := 1.U
        outReg.frameStart := emittedCodesReg === 0.U
        outReg.frameEnd := lastCode
        outValidReg := true.B
        bitsInCodeReg := 0.U
        remainderReg := 0.U
      }.otherwise {
        bitsInCodeReg := bitsInCodeReg + 1.U
        remainderReg := assembled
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

object EmitRiceFixedRemainderEncoderUInt16B63K13 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new RiceFixedRemainderEncoder(16, 63, 13),
    Array("--target-dir", "build/rice_fixed_remainder_encoder_uint16_b63_k13"))
}

object EmitRiceFixedRemainderDecoderUInt16B63K13 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new RiceFixedRemainderDecoder(16, 63, 13),
    Array("--target-dir", "build/rice_fixed_remainder_decoder_uint16_b63_k13"))
}
