/*
 * ReMoZ | coding | RiceMappedValueJoiner, RiceMappedValueSplitter
 *
 * Split a mapped residual into its Rice quotient and remainder.
 * - Each output can stall independently without losing its partner.
 * - The joiner checks both frame markers and ranges before reconstructing the value.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Splits a bounded frame of unsigned mapped values into Rice quotients and
  * remainders.
  *
  * For every accepted value x, the outputs are q = x >> k and
  * r = x & (2^k - 1).  Both output records are reserved atomically, but their
  * Decoupled handshakes may complete independently.  This prevents a stalled
  * consumer from duplicating or detaching either half of a mapped value.
  *
  * The input is deliberately a residual-only frame.  A codec-level controller
  * remains responsible for removing and retaining an uncoded block reference.
  */
class RiceMappedValueSplitter(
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
    val in = Flipped(Decoupled(new CodeBeat(1, sampleBits)))
    val quotient = Decoupled(new CodeBeat(1, sampleBits))
    val remainder = Decoupled(new CodeBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  private val configuredReg = RegInit(false.B)
  private val drainReg = RegInit(false.B)
  private val codeCountReg = Reg(UInt(CountBits.W))
  private val kReg = Reg(UInt(RiceFieldWidths.kBits(maxK).W))
  private val acceptedCodesReg = RegInit(0.U(CountBits.W))
  private val quotientReg = Reg(new CodeBeat(1, sampleBits))
  private val remainderReg = Reg(new CodeBeat(1, sampleBits))
  private val quotientValidReg = RegInit(false.B)
  private val remainderValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := !configuredReg && !drainReg &&
    !quotientValidReg && !remainderValidReg
  io.in.ready := (configuredReg &&
    !quotientValidReg && !remainderValidReg) || drainReg
  io.quotient.valid := quotientValidReg
  io.quotient.bits := quotientReg
  io.remainder.valid := remainderValidReg
  io.remainder.bits := remainderReg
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
      acceptedCodesReg := 0.U
    }
  }

  when(drainReg && io.in.fire && io.in.bits.frameEnd) {
    drainReg := false.B
  }

  when(configuredReg && io.in.fire) {
    val first = acceptedCodesReg === 0.U
    val last = acceptedCodesReg + 1.U === codeCountReg
    val malformed = io.in.bits.nCodes =/= 1.U ||
      io.in.bits.frameStart =/= first ||
      io.in.bits.frameEnd =/= last

    when(malformed) {
      configuredReg := false.B
      acceptedCodesReg := 0.U
      quotientValidReg := false.B
      remainderValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      drainReg := !io.in.bits.frameEnd
    }.otherwise {
      val maskWide = (1.U((sampleBits + 1).W) << kReg) - 1.U
      quotientReg.codes(0) := io.in.bits.codes(0) >> kReg
      quotientReg.nCodes := 1.U
      quotientReg.frameStart := first
      quotientReg.frameEnd := last
      remainderReg.codes(0) :=
        io.in.bits.codes(0) & maskWide(sampleBits - 1, 0)
      remainderReg.nCodes := 1.U
      remainderReg.frameStart := first
      remainderReg.frameEnd := last
      quotientValidReg := true.B
      remainderValidReg := true.B
      acceptedCodesReg := acceptedCodesReg + 1.U
    }
  }

  when(io.quotient.fire) {
    quotientValidReg := false.B
  }
  when(io.remainder.fire) {
    remainderValidReg := false.B
  }

  val quotientCompletes = !quotientValidReg || io.quotient.fire
  val remainderCompletes = !remainderValidReg || io.remainder.fire
  when((quotientValidReg || remainderValidReg) &&
      quotientCompletes && remainderCompletes) {
    when(quotientReg.frameEnd) {
      configuredReg := false.B
      acceptedCodesReg := 0.U
    }
  }
}

/**
  * Exact inverse of [[RiceMappedValueSplitter]] for canonical paired frames.
  *
  * Quotient and remainder beats are accepted together only when an output slot
  * is free.  Their framing and numeric domains are checked before publishing
  * (q << k) | r.  On a malformed pair, each physical input is drained through
  * its own frame end so a subsequent command cannot inherit stale data.
  */
class RiceMappedValueJoiner(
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
    val quotient = Flipped(Decoupled(new CodeBeat(1, sampleBits)))
    val remainder = Flipped(Decoupled(new CodeBeat(1, sampleBits)))
    val out = Decoupled(new CodeBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  private val configuredReg = RegInit(false.B)
  private val drainQuotientReg = RegInit(false.B)
  private val drainRemainderReg = RegInit(false.B)
  private val codeCountReg = Reg(UInt(CountBits.W))
  private val kReg = Reg(UInt(RiceFieldWidths.kBits(maxK).W))
  private val acceptedCodesReg = RegInit(0.U(CountBits.W))
  private val outReg = Reg(new CodeBeat(1, sampleBits))
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  private val pairReady = configuredReg && !outValidReg &&
    !drainQuotientReg && !drainRemainderReg

  io.cfg.ready := !configuredReg && !drainQuotientReg &&
    !drainRemainderReg && !outValidReg
  io.quotient.ready := drainQuotientReg ||
    (pairReady && io.remainder.valid)
  io.remainder.ready := drainRemainderReg ||
    (pairReady && io.quotient.valid)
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
      acceptedCodesReg := 0.U
    }
  }

  when(drainQuotientReg && io.quotient.fire &&
      io.quotient.bits.frameEnd) {
    drainQuotientReg := false.B
  }
  when(drainRemainderReg && io.remainder.fire &&
      io.remainder.bits.frameEnd) {
    drainRemainderReg := false.B
  }

  val pairFire = configuredReg &&
    io.quotient.fire && io.remainder.fire
  when(pairFire) {
    val first = acceptedCodesReg === 0.U
    val last = acceptedCodesReg + 1.U === codeCountReg
    val quotientLimit = ((BigInt(1) << sampleBits) - 1).U >> kReg
    val remainderLimit = (1.U((sampleBits + 1).W) << kReg) - 1.U
    val markerMalformed =
      io.quotient.bits.nCodes =/= 1.U ||
      io.remainder.bits.nCodes =/= 1.U ||
      io.quotient.bits.frameStart =/= first ||
      io.remainder.bits.frameStart =/= first ||
      io.quotient.bits.frameEnd =/= last ||
      io.remainder.bits.frameEnd =/= last
    val outsideDomain =
      io.quotient.bits.codes(0) > quotientLimit ||
      io.remainder.bits.codes(0) > remainderLimit
    val joinedWide =
      (Cat(0.U(1.W), io.quotient.bits.codes(0)) << kReg) |
        Cat(0.U(1.W), io.remainder.bits.codes(0))
    val joinedOverflow =
      joinedWide > ((BigInt(1) << sampleBits) - 1).U

    when(markerMalformed || outsideDomain || joinedOverflow) {
      configuredReg := false.B
      acceptedCodesReg := 0.U
      outValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := Mux(
        outsideDomain || joinedOverflow,
        StreamStatus.ArithmeticOverflow,
        StreamStatus.ProtocolViolation)
      drainQuotientReg := !io.quotient.bits.frameEnd
      drainRemainderReg := !io.remainder.bits.frameEnd
    }.otherwise {
      outReg.codes(0) := joinedWide(sampleBits - 1, 0)
      outReg.nCodes := 1.U
      outReg.frameStart := first
      outReg.frameEnd := last
      outValidReg := true.B
      acceptedCodesReg := acceptedCodesReg + 1.U
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(io.out.bits.frameEnd) {
      configuredReg := false.B
      acceptedCodesReg := 0.U
    }
  }
}

object EmitRiceMappedValueSplitterUInt16B63K13 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new RiceMappedValueSplitter(16, 63, 13),
    Array("--target-dir", "build/rice_mapped_value_splitter_uint16_b63_k13"))
}

object EmitRiceMappedValueJoinerUInt16B63K13 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new RiceMappedValueJoiner(16, 63, 13),
    Array("--target-dir", "build/rice_mapped_value_joiner_uint16_b63_k13"))
}
