/*
 * ReMoZ | ccsds121 | CcsdsBasicSequenceByteParser
 *
 * - Inputs: cfg (CcsdsBasicSequenceParseConfig), block (BlockTag), in (ByteBeat).
 * - Outputs: parseCfg, out, blockComplete, info, error, busy.
 */

package modularhwcomp.formats.ccsds121

import chisel3._
import chisel3.util._
import modularhwcomp.coding.SemanticTerminatedMsbByteToEntropyBit
import modularhwcomp.protocol._

/**
  * Validates one padded byte sequence and restores local Basic block frames.
  *
  * The command supplies only the physical byte count. Exact [[BlockTag]]
  * commands supply each block's residual count. A small shadow of the Basic
  * grammar locates block boundaries from option, unary, remainder, and raw
  * lengths, then terminates the reusable byte/bit adapter on the final field
  * and regenerates local frame markers for [[CcsdsBasicBlockParser]]. Neither
  * sequence nor block logical bit lengths are supplied out of band.
  *
  * Nonzero terminal padding is rejected before any logical bit from the final
  * byte is exposed. Earlier blocks are not rolled back by a late error; a
  * complete inverse can add block-atomic storage at its publication boundary.
  */
class CcsdsBasicSequenceByteParser(
    val sampleBits: Int = 16,
    val maxCodes: Int = 63,
    val maxK: Int = 13,
    val maxBlocks: Int = 64,
    val maxBits: Int = 65792,
    val frameIdBits: Int = 16
) extends Module {
  CcsdsBasicBlockWidths.requireParameters(
    sampleBits, maxCodes, maxK, frameIdBits)
  CcsdsBasicSequenceWidths.requireParameters(
    maxBlocks, maxBits, frameIdBits)

  private val BlockCountBits =
    CcsdsBasicSequenceWidths.blockCountBits(maxBlocks)
  private val BitCountBits =
    CcsdsBasicSequenceWidths.bitCountBits(maxBits)
  private val ByteCountBits =
    CcsdsBasicSequenceWidths.byteCountBits(maxBits)
  private val MaxBytes = (maxBits + 7) / 8
  private val CodeCountBits =
    CcsdsBasicBlockWidths.countBits(maxCodes)
  private val KBits = RiceFieldWidths.kBits(maxK)
  private val ReferenceIndexBits = math.max(1, log2Ceil(sampleBits))
  private val RawBitCountBits =
    math.max(1, log2Ceil(maxCodes * sampleBits + 1))
  private val RemainderBitCountBits =
    math.max(1, log2Ceil(maxCodes * maxK + 1))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new CcsdsBasicSequenceParseConfig(
        maxBlocks, maxBits, frameIdBits)))
    val block = Flipped(Decoupled(new BlockTag))
    val in = Flipped(Decoupled(new ByteBeat(1)))

    val parseCfg = Decoupled(
      new CcsdsBasicBlockParseConfig(maxCodes, frameIdBits))
    val out = Decoupled(new EntropyBitBeat)
    val blockComplete = Valid(new BlockTag)
    val info = Decoupled(
      new CcsdsBasicSequenceInfo(maxBlocks, maxBits, frameIdBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildReg
  private val unpacker = withReset(childReset) {
    Module(new SemanticTerminatedMsbByteToEntropyBit(
      MaxBytes, frameIdBits))
  }

  private object ShadowState extends ChiselEnum {
    val option, reference, unary, remainder, raw = Value
  }

  private val sequenceActiveReg = RegInit(false.B)
  private val unpackerCfgPendingReg = RegInit(false.B)
  private val sequenceInfoPendingReg = RegInit(false.B)
  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val blockCountReg = Reg(UInt(BlockCountBits.W))
  private val byteCountReg = Reg(UInt(ByteCountBits.W))
  private val blocksCompletedReg = RegInit(0.U(BlockCountBits.W))
  private val totalBitsReg = RegInit(0.U(BitCountBits.W))

  private val blockActiveReg = RegInit(false.B)
  private val blockTagReg = Reg(new BlockTag)
  private val codeCountReg = Reg(UInt(CodeCountBits.W))
  private val parseCfgReg = Reg(
    new CcsdsBasicBlockParseConfig(maxCodes, frameIdBits))
  private val parseCfgValidReg = RegInit(false.B)

  private val shadowStateReg = RegInit(ShadowState.option)
  private val optionAccumulatorReg = RegInit(0.U(4.W))
  private val optionBitIndexReg = RegInit(0.U(2.W))
  private val referenceBitIndexReg =
    RegInit(0.U(ReferenceIndexBits.W))
  private val rawModeReg = RegInit(false.B)
  private val kReg = RegInit(0.U(KBits.W))
  private val unaryCodeCountReg = RegInit(0.U(CodeCountBits.W))
  private val rawBitCountReg = RegInit(0.U(RawBitCountBits.W))
  private val remainderBitCountReg =
    RegInit(0.U(RemainderBitCountBits.W))

  private val blockCompleteValidReg = RegInit(false.B)
  private val blockCompleteReg = Reg(new BlockTag)
  private val infoValidReg = RegInit(false.B)
  private val infoReg = Reg(
    new CcsdsBasicSequenceInfo(maxBlocks, maxBits, frameIdBits))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  abortChildReg := false.B
  blockCompleteValidReg := false.B
  errorValidReg := false.B

  private def resetShadow(): Unit = {
    shadowStateReg := ShadowState.option
    optionAccumulatorReg := 0.U
    optionBitIndexReg := 0.U
    referenceBitIndexReg := 0.U
    rawModeReg := false.B
    kReg := 0.U
    unaryCodeCountReg := 0.U
    rawBitCountReg := 0.U
    remainderBitCountReg := 0.U
  }

  private def abort(status: StreamStatus.Type): Unit = {
    abortChildReg := true.B
    sequenceActiveReg := false.B
    unpackerCfgPendingReg := false.B
    sequenceInfoPendingReg := false.B
    blockActiveReg := false.B
    parseCfgValidReg := false.B
    blocksCompletedReg := 0.U
    totalBitsReg := 0.U
    infoValidReg := false.B
    resetShadow()
    errorValidReg := true.B
    errorStatusReg := status
  }

  io.cfg.ready := !sequenceActiveReg && !unpackerCfgPendingReg &&
    !sequenceInfoPendingReg &&
    !blockActiveReg && !parseCfgValidReg && !infoValidReg &&
    !unpacker.io.out.valid && !unpacker.io.info.valid
  io.block.ready := sequenceActiveReg && !unpackerCfgPendingReg &&
    !blockActiveReg && !parseCfgValidReg

  unpacker.io.cfg.valid := unpackerCfgPendingReg
  unpacker.io.cfg.bits.frameId := frameIdReg
  unpacker.io.cfg.bits.byteCount := byteCountReg

  unpacker.io.in.valid := blockActiveReg && io.in.valid
  unpacker.io.in.bits := io.in.bits
  io.in.ready := blockActiveReg && unpacker.io.in.ready

  io.parseCfg.valid := parseCfgValidReg
  io.parseCfg.bits := parseCfgReg

  private val optionNext =
    Cat(optionAccumulatorReg(2, 0), unpacker.io.out.bits.bit)
  private val optionCompletes =
    shadowStateReg === ShadowState.option && optionBitIndexReg === 3.U
  private val unsupportedOption = optionCompletes &&
    (optionNext === 0.U ||
      (optionNext =/= 15.U && optionNext > (maxK + 1).U))

  private val unaryLastCode = shadowStateReg === ShadowState.unary &&
    unpacker.io.out.bits.bit &&
    unaryCodeCountReg +& 1.U === codeCountReg
  private val rawLastBit = shadowStateReg === ShadowState.raw &&
    rawBitCountReg +& 1.U === codeCountReg * sampleBits.U
  private val remainderLastBit =
    shadowStateReg === ShadowState.remainder &&
      remainderBitCountReg +& 1.U === codeCountReg * kReg
  private val localEnd = rawLastBit || remainderLastBit ||
    (unaryLastCode && kReg === 0.U)
  private val localStart = shadowStateReg === ShadowState.option &&
    optionBitIndexReg === 0.U
  private val expectedSequenceStart = totalBitsReg === 0.U
  private val expectedSequenceEnd = localEnd && blockTagReg.lastBlock
  unpacker.io.logicalEnd := expectedSequenceEnd
  private val sequenceMarkerMalformed =
    unpacker.io.out.bits.frameStart =/= expectedSequenceStart ||
      unpacker.io.out.bits.frameEnd =/= expectedSequenceEnd
  private val sequenceCapacityExceeded =
    unpacker.io.out.valid && totalBitsReg === maxBits.U
  private val bitMalformed = unsupportedOption || sequenceMarkerMalformed ||
    sequenceCapacityExceeded

  io.out.valid := blockActiveReg && unpacker.io.out.valid && !bitMalformed
  io.out.bits.bit := unpacker.io.out.bits.bit
  io.out.bits.frameStart := localStart
  io.out.bits.frameEnd := localEnd
  unpacker.io.out.ready := blockActiveReg && Mux(
    unpacker.io.out.valid && bitMalformed, true.B, io.out.ready)

  io.blockComplete.valid := blockCompleteValidReg
  io.blockComplete.bits := blockCompleteReg
  private val childInfoMismatch = unpacker.io.info.valid &&
    (unpacker.io.info.bits.frameId =/= frameIdReg ||
      unpacker.io.info.bits.bitCount =/= totalBitsReg ||
      unpacker.io.info.bits.byteCount =/= byteCountReg)
  unpacker.io.info.ready := sequenceInfoPendingReg &&
    !infoValidReg && !childInfoMismatch

  io.info.valid := infoValidReg && !childInfoMismatch
  io.info.bits := infoReg
  // Child faults are captured by `abort` below and published once on the next
  // cycle; forwarding the child pulse directly would duplicate every error.
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := sequenceActiveReg || unpackerCfgPendingReg || blockActiveReg ||
    sequenceInfoPendingReg || parseCfgValidReg || infoValidReg ||
    unpacker.io.out.valid || unpacker.io.info.valid

  when(io.info.fire) {
    infoValidReg := false.B
  }

  when(io.cfg.fire) {
    when(io.cfg.bits.blockCount === 0.U ||
        io.cfg.bits.blockCount > maxBlocks.U ||
        io.cfg.bits.byteCount === 0.U ||
        io.cfg.bits.byteCount > MaxBytes.U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      blockCountReg := io.cfg.bits.blockCount
      byteCountReg := io.cfg.bits.byteCount
      blocksCompletedReg := 0.U
      totalBitsReg := 0.U
      sequenceActiveReg := true.B
      unpackerCfgPendingReg := true.B
      sequenceInfoPendingReg := false.B
      resetShadow()
    }
  }

  when(unpacker.io.cfg.fire) {
    unpackerCfgPendingReg := false.B
  }

  when(io.block.fire) {
    val expectedLast =
      blocksCompletedReg +& 1.U === blockCountReg
    val invalid = io.block.bits.frameId =/= frameIdReg ||
      io.block.bits.blockIndex =/= blocksCompletedReg ||
      io.block.bits.itemCount < 2.U ||
      io.block.bits.itemCount > (maxCodes + 1).U ||
      io.block.bits.lastBlock =/= expectedLast
    when(invalid) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      blockTagReg := io.block.bits
      codeCountReg :=
        (io.block.bits.itemCount - 1.U)(CodeCountBits - 1, 0)
      parseCfgReg.frameId := io.block.bits.frameId
      parseCfgReg.codeCount :=
        (io.block.bits.itemCount - 1.U)(CodeCountBits - 1, 0)
      parseCfgValidReg := true.B
      resetShadow()
    }
  }

  when(io.parseCfg.fire) {
    parseCfgValidReg := false.B
    blockActiveReg := true.B
  }

  when(blockActiveReg && unpacker.io.out.fire && bitMalformed) {
    abort(Mux(
      sequenceCapacityExceeded,
      StreamStatus.CapacityExceeded,
      Mux(
        unsupportedOption,
        StreamStatus.UnsupportedConfig,
        StreamStatus.ProtocolViolation)))
  }

  when(io.out.fire) {
    val totalNext = totalBitsReg + 1.U
    totalBitsReg := totalNext

    switch(shadowStateReg) {
      is(ShadowState.option) {
        optionAccumulatorReg := optionNext
        when(optionBitIndexReg === 3.U) {
          rawModeReg := optionNext === 15.U
          kReg := Mux(optionNext === 15.U, 0.U, optionNext - 1.U)
          optionBitIndexReg := 0.U
          referenceBitIndexReg := 0.U
          shadowStateReg := ShadowState.reference
        }.otherwise {
          optionBitIndexReg := optionBitIndexReg + 1.U
        }
      }
      is(ShadowState.reference) {
        when(referenceBitIndexReg === (sampleBits - 1).U) {
          referenceBitIndexReg := 0.U
          shadowStateReg := Mux(
            rawModeReg, ShadowState.raw, ShadowState.unary)
        }.otherwise {
          referenceBitIndexReg := referenceBitIndexReg + 1.U
        }
      }
      is(ShadowState.unary) {
        when(unpacker.io.out.bits.bit) {
          unaryCodeCountReg := unaryCodeCountReg + 1.U
          when(unaryLastCode && kReg =/= 0.U) {
            remainderBitCountReg := 0.U
            shadowStateReg := ShadowState.remainder
          }
        }
      }
      is(ShadowState.remainder) {
        remainderBitCountReg := remainderBitCountReg + 1.U
      }
      is(ShadowState.raw) {
        rawBitCountReg := rawBitCountReg + 1.U
      }
    }

    when(localEnd) {
      blockCompleteReg := blockTagReg
      blockCompleteValidReg := true.B
      blockActiveReg := false.B
      blocksCompletedReg := blocksCompletedReg + 1.U
      resetShadow()
      when(blockTagReg.lastBlock) {
        sequenceActiveReg := false.B
        sequenceInfoPendingReg := true.B
      }
    }
  }

  when(unpacker.io.info.fire) {
    sequenceInfoPendingReg := false.B
    infoReg.frameId := unpacker.io.info.bits.frameId
    infoReg.blockCount := blockCountReg
    infoReg.bitCount := unpacker.io.info.bits.bitCount
    infoReg.byteCount := unpacker.io.info.bits.byteCount
    infoValidReg := true.B
  }

  when(childInfoMismatch) {
    abort(StreamStatus.InternalError)
  }

  when(unpacker.io.error.valid && !errorValidReg) {
    abort(unpacker.io.error.bits)
  }
}

/** Emits the selected 4,096-sample UInt16 sequence-byte inverse boundary. */
object EmitCcsdsBasicSequenceByteParserUInt16B64X64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new CcsdsBasicSequenceByteParser(16, 63, 13, 64, 65792, 16),
    Array(
      "--target-dir",
      "build/ccsds_basic_sequence_byte_parser_uint16_b64_x64"))
}
