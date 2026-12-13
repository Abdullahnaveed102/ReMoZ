/*
 * ReMoZ | ccsds121 | CcsdsBasicBlockFormatter
 *
 * - Inputs: cfg, raw, unary, remainder.
 * - Outputs: out (EntropyBitBeat), info (CcsdsBasicBlockInfo), error (StreamStatus).
 */

package modularhwcomp.formats.ccsds121

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes one constrained CCSDS 121 Basic coding block as exact MSB-first
  * bits.
  *
  * Split mode emits the four-bit option identifier k+1, the uncoded reference,
  * every unary quotient, and then every fixed-k remainder.  Raw mode emits ID
  * 15, the reference, and all fixed-width mapped residuals.  There is no
  * inter-field or inter-block padding; an enclosing sequence packer may add
  * zero fill only after the final block.
  *
  * The formatter owns no mapped-value storage.  Its raw, unary, and remainder
  * inputs are mutually exclusive phase streams selected by configuration.
  */
class CcsdsBasicBlockFormatter(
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
  private val ValidBitCountBits =
    CcsdsBasicBlockWidths.validBitCountBits(sampleBits, maxCodes, maxK)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new CcsdsBasicBlockFormatConfig(
      sampleBits, maxCodes, maxK, frameIdBits)))
    val raw = Flipped(Decoupled(new CodeBeat(1, sampleBits)))
    val unary = Flipped(Decoupled(new EntropyBitBeat))
    val remainder = Flipped(Decoupled(new EntropyBitBeat))
    val out = Decoupled(new EntropyBitBeat)
    val info = Decoupled(new CcsdsBasicBlockInfo(
      sampleBits, maxCodes, maxK, frameIdBits))
    val error = Valid(StreamStatus())
  })

  private object State extends ChiselEnum {
    val idle, option, reference, unary, remainder, raw,
        drainUnary, drainRemainder, drainRaw = Value
  }
  private val stateReg = RegInit(State.idle)
  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val codeCountReg = Reg(UInt(CountBits.W))
  private val rawModeReg = RegInit(false.B)
  private val kReg = Reg(UInt(KBits.W))
  private val referenceReg = Reg(UInt(sampleBits.W))
  private val optionIdReg = Reg(UInt(4.W))
  private val optionBitIndexReg = RegInit(0.U(2.W))
  private val referenceBitIndexReg =
    RegInit(0.U(HeaderIndexBits.W))
  private val emittedBitsReg = RegInit(0.U(ValidBitCountBits.W))

  private val unaryFirstReg = RegInit(true.B)
  private val unaryCodeCountReg = RegInit(0.U(CountBits.W))
  private val unaryBitCountReg =
    RegInit(0.U(UnaryBitCountBits.W))
  private val remainderBitCountReg =
    RegInit(0.U(RemainderBitCountBits.W))

  private val rawAcceptedCodesReg = RegInit(0.U(CountBits.W))
  private val rawCodeReg = Reg(UInt(sampleBits.W))
  private val rawCodeActiveReg = RegInit(false.B)
  private val rawCodeLastReg = RegInit(false.B)
  private val rawBitIndexReg = RegInit(0.U(HeaderIndexBits.W))

  private val infoReg = Reg(new CcsdsBasicBlockInfo(
    sampleBits, maxCodes, maxK, frameIdBits))
  private val infoValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := stateReg === State.idle && !infoValidReg
  io.raw.ready := false.B
  io.unary.ready := false.B
  io.remainder.ready := false.B
  io.out.valid := false.B
  io.out.bits.bit := false.B
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd := false.B
  io.info.valid := infoValidReg
  io.info.bits := infoReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.info.fire) {
    infoValidReg := false.B
  }

  private def publishInfo(nextBits: UInt): Unit = {
    infoReg.frameId := frameIdReg
    infoReg.codeCount := codeCountReg
    infoReg.raw := rawModeReg
    infoReg.k := kReg
    infoReg.validBits := nextBits
    infoValidReg := true.B
    stateReg := State.idle
    emittedBitsReg := 0.U
  }

  when(io.cfg.fire) {
    val invalid = io.cfg.bits.codeCount === 0.U ||
      io.cfg.bits.codeCount > maxCodes.U ||
      io.cfg.bits.k > maxK.U ||
      (io.cfg.bits.raw && io.cfg.bits.k =/= 0.U)
    when(invalid) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      codeCountReg := io.cfg.bits.codeCount
      rawModeReg := io.cfg.bits.raw
      kReg := io.cfg.bits.k
      referenceReg := io.cfg.bits.reference
      optionIdReg := Mux(
        io.cfg.bits.raw, 15.U, io.cfg.bits.k + 1.U)
      optionBitIndexReg := 0.U
      referenceBitIndexReg := 0.U
      emittedBitsReg := 0.U
      unaryFirstReg := true.B
      unaryCodeCountReg := 0.U
      unaryBitCountReg := 0.U
      remainderBitCountReg := 0.U
      rawAcceptedCodesReg := 0.U
      rawCodeActiveReg := false.B
      rawBitIndexReg := 0.U
      stateReg := State.option
    }
  }

  val unaryLastCode = io.unary.bits.bit &&
    unaryCodeCountReg + 1.U === codeCountReg
  val unaryMarkerMalformed =
    io.unary.bits.frameStart =/= unaryFirstReg ||
    io.unary.bits.frameEnd =/= unaryLastCode
  val unaryMaximumBits = codeCountReg << sampleBits
  val unaryCapacityExceeded =
    unaryBitCountReg +& 1.U >= unaryMaximumBits && !unaryLastCode
  val unaryInvalid = unaryMarkerMalformed || unaryCapacityExceeded

  val expectedRemainderBits =
    codeCountReg * kReg
  val remainderLastBit =
    remainderBitCountReg + 1.U === expectedRemainderBits
  val remainderMalformed =
    io.remainder.bits.frameStart =/= (remainderBitCountReg === 0.U) ||
    io.remainder.bits.frameEnd =/= remainderLastBit

  switch(stateReg) {
    is(State.option) {
      io.out.valid := true.B
      io.out.bits.bit := optionIdReg(3.U - optionBitIndexReg)
      io.out.bits.frameStart := optionBitIndexReg === 0.U
    }
    is(State.reference) {
      io.out.valid := true.B
      io.out.bits.bit :=
        referenceReg((sampleBits - 1).U - referenceBitIndexReg)
    }
    is(State.unary) {
      io.out.valid := io.unary.valid && !unaryInvalid
      io.out.bits.bit := io.unary.bits.bit
      io.out.bits.frameEnd := unaryLastCode && kReg === 0.U
      io.unary.ready := Mux(
        io.unary.valid && unaryInvalid, true.B, io.out.ready)
    }
    is(State.remainder) {
      io.out.valid := io.remainder.valid && !remainderMalformed
      io.out.bits.bit := io.remainder.bits.bit
      io.out.bits.frameEnd := remainderLastBit
      io.remainder.ready := Mux(
        io.remainder.valid && remainderMalformed, true.B, io.out.ready)
    }
    is(State.raw) {
      io.raw.ready := !rawCodeActiveReg
      io.out.valid := rawCodeActiveReg
      io.out.bits.bit :=
        rawCodeReg((sampleBits - 1).U - rawBitIndexReg)
      io.out.bits.frameEnd :=
        rawCodeLastReg && rawBitIndexReg === (sampleBits - 1).U
    }
    is(State.drainUnary) {
      io.unary.ready := true.B
    }
    is(State.drainRemainder) {
      io.remainder.ready := true.B
    }
    is(State.drainRaw) {
      io.raw.ready := true.B
    }
  }

  when(stateReg === State.unary && io.unary.fire && unaryInvalid) {
    errorValidReg := true.B
    errorStatusReg := Mux(
      unaryCapacityExceeded,
      StreamStatus.CapacityExceeded,
      StreamStatus.ProtocolViolation)
    stateReg := Mux(
      io.unary.bits.frameEnd, State.idle, State.drainUnary)
    emittedBitsReg := 0.U
  }
  when(stateReg === State.remainder &&
      io.remainder.fire && remainderMalformed) {
    errorValidReg := true.B
    errorStatusReg := StreamStatus.ProtocolViolation
    stateReg := Mux(
      io.remainder.bits.frameEnd, State.idle, State.drainRemainder)
    emittedBitsReg := 0.U
  }

  when(stateReg === State.raw && io.raw.fire) {
    val first = rawAcceptedCodesReg === 0.U
    val last = rawAcceptedCodesReg + 1.U === codeCountReg
    val malformed = io.raw.bits.nCodes =/= 1.U ||
      io.raw.bits.frameStart =/= first ||
      io.raw.bits.frameEnd =/= last
    when(malformed) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      stateReg := Mux(
        io.raw.bits.frameEnd, State.idle, State.drainRaw)
      rawAcceptedCodesReg := 0.U
      emittedBitsReg := 0.U
    }.otherwise {
      rawCodeReg := io.raw.bits.codes(0)
      rawCodeActiveReg := true.B
      rawCodeLastReg := last
      rawBitIndexReg := 0.U
      rawAcceptedCodesReg := rawAcceptedCodesReg + 1.U
    }
  }

  when(stateReg === State.drainUnary &&
      io.unary.fire && io.unary.bits.frameEnd) {
    stateReg := State.idle
  }
  when(stateReg === State.drainRemainder &&
      io.remainder.fire && io.remainder.bits.frameEnd) {
    stateReg := State.idle
  }
  when(stateReg === State.drainRaw &&
      io.raw.fire && io.raw.bits.frameEnd) {
    stateReg := State.idle
  }

  when(io.out.fire) {
    val emittedNext = emittedBitsReg + 1.U
    emittedBitsReg := emittedNext
    switch(stateReg) {
      is(State.option) {
        when(optionBitIndexReg === 3.U) {
          optionBitIndexReg := 0.U
          referenceBitIndexReg := 0.U
          stateReg := State.reference
        }.otherwise {
          optionBitIndexReg := optionBitIndexReg + 1.U
        }
      }
      is(State.reference) {
        when(referenceBitIndexReg === (sampleBits - 1).U) {
          referenceBitIndexReg := 0.U
          stateReg := Mux(rawModeReg, State.raw, State.unary)
        }.otherwise {
          referenceBitIndexReg := referenceBitIndexReg + 1.U
        }
      }
      is(State.unary) {
        unaryFirstReg := false.B
        unaryBitCountReg := unaryBitCountReg + 1.U
        when(io.unary.bits.bit) {
          unaryCodeCountReg := unaryCodeCountReg + 1.U
        }
        when(unaryLastCode) {
          when(kReg === 0.U) {
            publishInfo(emittedNext)
          }.otherwise {
            remainderBitCountReg := 0.U
            stateReg := State.remainder
          }
        }
      }
      is(State.remainder) {
        remainderBitCountReg := remainderBitCountReg + 1.U
        when(remainderLastBit) {
          publishInfo(emittedNext)
        }
      }
      is(State.raw) {
        when(rawBitIndexReg === (sampleBits - 1).U) {
          rawCodeActiveReg := false.B
          rawBitIndexReg := 0.U
          when(rawCodeLastReg) {
            publishInfo(emittedNext)
          }
        }.otherwise {
          rawBitIndexReg := rawBitIndexReg + 1.U
        }
      }
    }
  }
}

object EmitCcsdsBasicBlockFormatterUInt16B63K13 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new CcsdsBasicBlockFormatter(16, 63, 13),
    Array("--target-dir", "build/ccsds_basic_block_formatter_uint16_b63_k13"))
}
