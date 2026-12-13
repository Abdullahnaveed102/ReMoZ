/*
 * ReMoZ | ccsds121 | CcsdsBasicSequenceBytePacker
 *
 * - Inputs: cfg (CcsdsBasicSequenceFormatConfig), block (BlockTag), in (EntropyBitBeat).
 * - Outputs: out, blockComplete, info, error, busy.
 */

package modularhwcomp.formats.ccsds121

import chisel3._
import chisel3.util._
import modularhwcomp.coding.FramedMsbEntropyBitToByte
import modularhwcomp.protocol._

/**
  * Concatenates locally framed CCSDS Basic blocks and pads only the sequence.
  *
  * Each block is preceded by an exact [[BlockTag]]. Local block start/end
  * markers are validated and rewritten into one sequence-level bit frame. The
  * existing generic MSB bit/byte adapter then places the first bit in byte bit
  * seven and zero-fills only the unused low bits of the final sequence byte.
  * Consequently, no byte alignment or padding is introduced between blocks.
  *
  * `blockComplete` means the terminal bit of that block was accepted by the
  * generic packer. It does not imply that the corresponding byte or final info
  * has left this module. A late protocol error cannot retract bytes that were
  * already accepted by the sink; the parent must treat the sequence atomically
  * when rollback is required.
  */
class CcsdsBasicSequenceBytePacker(
    val maxCodes: Int = 63,
    val maxBlocks: Int = 64,
    val maxBits: Int = 65792,
    val frameIdBits: Int = 16
) extends Module {
  require(maxCodes >= 1 && maxCodes <= 4095)
  CcsdsBasicSequenceWidths.requireParameters(
    maxBlocks, maxBits, frameIdBits)

  private val BlockCountBits =
    CcsdsBasicSequenceWidths.blockCountBits(maxBlocks)
  private val BitCountBits =
    CcsdsBasicSequenceWidths.bitCountBits(maxBits)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new CcsdsBasicSequenceFormatConfig(maxBlocks, frameIdBits)))
    val block = Flipped(Decoupled(new BlockTag))
    val in = Flipped(Decoupled(new EntropyBitBeat))

    val out = Decoupled(new ByteBeat(1))
    val blockComplete = Valid(new BlockTag)
    val info = Decoupled(
      new CcsdsBasicSequenceInfo(maxBlocks, maxBits, frameIdBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildReg
  private val packer = withReset(childReset) {
    Module(new FramedMsbEntropyBitToByte(maxBits, frameIdBits))
  }

  private val sequenceActiveReg = RegInit(false.B)
  private val packerCfgPendingReg = RegInit(false.B)
  private val awaitInfoReg = RegInit(false.B)
  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val blockCountReg = Reg(UInt(BlockCountBits.W))
  private val blockIndexReg = RegInit(0.U(BlockCountBits.W))
  private val totalBitsReg = RegInit(0.U(BitCountBits.W))
  private val finalBitCountReg = Reg(UInt(BitCountBits.W))

  private val blockActiveReg = RegInit(false.B)
  private val blockTagReg = Reg(new BlockTag)
  private val bitsInBlockReg = RegInit(0.U(BitCountBits.W))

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

  private def abort(status: StreamStatus.Type): Unit = {
    abortChildReg := true.B
    sequenceActiveReg := false.B
    packerCfgPendingReg := false.B
    awaitInfoReg := false.B
    blockActiveReg := false.B
    blockIndexReg := 0.U
    totalBitsReg := 0.U
    bitsInBlockReg := 0.U
    infoValidReg := false.B
    errorValidReg := true.B
    errorStatusReg := status
  }

  io.cfg.ready := !sequenceActiveReg && !packerCfgPendingReg &&
    !awaitInfoReg && !blockActiveReg && !infoValidReg &&
    !packer.io.out.valid && !packer.io.info.valid
  io.block.ready := sequenceActiveReg && !packerCfgPendingReg &&
    !blockActiveReg

  packer.io.cfg.valid := packerCfgPendingReg
  packer.io.cfg.bits.frameId := frameIdReg

  private val expectedBlockStart = bitsInBlockReg === 0.U
  private val sequenceEnd = io.in.bits.frameEnd && blockTagReg.lastBlock
  private val seenNext = totalBitsReg +& 1.U
  private val markerMalformed =
    io.in.bits.frameStart =/= expectedBlockStart
  private val capacityMalformed = seenNext > maxBits.U ||
    (seenNext === maxBits.U && !sequenceEnd)
  private val inputMalformed = markerMalformed || capacityMalformed

  packer.io.in.valid := blockActiveReg && io.in.valid && !inputMalformed
  packer.io.in.bits.bit := io.in.bits.bit
  packer.io.in.bits.frameStart := totalBitsReg === 0.U
  packer.io.in.bits.frameEnd := sequenceEnd
  // Even an offending bit waits for the child input boundary. This prevents
  // an abort from discarding a previously reserved output byte.
  io.in.ready := blockActiveReg && packer.io.in.ready

  io.out.valid := packer.io.out.valid
  io.out.bits := packer.io.out.bits
  packer.io.out.ready := io.out.ready

  packer.io.info.ready := awaitInfoReg && !infoValidReg
  io.blockComplete.valid := blockCompleteValidReg
  io.blockComplete.bits := blockCompleteReg
  io.info.valid := infoValidReg
  io.info.bits := infoReg
  io.error.valid := errorValidReg || packer.io.error.valid
  io.error.bits := Mux(
    errorValidReg, errorStatusReg, packer.io.error.bits)
  io.busy := sequenceActiveReg || packerCfgPendingReg || awaitInfoReg ||
    blockActiveReg || infoValidReg || packer.io.out.valid ||
    packer.io.info.valid

  when(io.info.fire) {
    infoValidReg := false.B
  }

  when(io.cfg.fire) {
    when(io.cfg.bits.blockCount === 0.U ||
        io.cfg.bits.blockCount > maxBlocks.U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      blockCountReg := io.cfg.bits.blockCount
      blockIndexReg := 0.U
      totalBitsReg := 0.U
      bitsInBlockReg := 0.U
      sequenceActiveReg := true.B
      packerCfgPendingReg := true.B
    }
  }

  when(packer.io.cfg.fire) {
    packerCfgPendingReg := false.B
  }

  when(io.block.fire) {
    val expectedLast =
      blockIndexReg +& 1.U === blockCountReg
    val invalid = io.block.bits.frameId =/= frameIdReg ||
      io.block.bits.blockIndex =/= blockIndexReg ||
      io.block.bits.itemCount < 2.U ||
      io.block.bits.itemCount > (maxCodes + 1).U ||
      io.block.bits.lastBlock =/= expectedLast
    when(invalid) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      blockTagReg := io.block.bits
      blockActiveReg := true.B
      bitsInBlockReg := 0.U
    }
  }

  when(blockActiveReg && io.in.fire && inputMalformed) {
    abort(Mux(
      capacityMalformed,
      StreamStatus.CapacityExceeded,
      StreamStatus.ProtocolViolation))
  }

  when(packer.io.in.fire) {
    val acceptedNext = totalBitsReg + 1.U
    totalBitsReg := acceptedNext
    bitsInBlockReg := bitsInBlockReg + 1.U
    when(io.in.bits.frameEnd) {
      blockCompleteReg := blockTagReg
      blockCompleteValidReg := true.B
      blockActiveReg := false.B
      bitsInBlockReg := 0.U
      when(blockTagReg.lastBlock) {
        finalBitCountReg := acceptedNext
        sequenceActiveReg := false.B
        awaitInfoReg := true.B
      }.otherwise {
        blockIndexReg := blockIndexReg + 1.U
      }
    }
  }

  when(packer.io.info.fire) {
    val inconsistent = packer.io.info.bits.frameId =/= frameIdReg ||
      packer.io.info.bits.bitCount =/= finalBitCountReg ||
      packer.io.info.bits.byteCount =/=
        ((Cat(0.U(1.W), finalBitCountReg) + 7.U) >> 3)
    when(inconsistent) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      infoReg.frameId := frameIdReg
      infoReg.blockCount := blockCountReg
      infoReg.bitCount := packer.io.info.bits.bitCount
      infoReg.byteCount := packer.io.info.bits.byteCount
      infoValidReg := true.B
      awaitInfoReg := false.B
    }
  }

  when(packer.io.error.valid && !errorValidReg) {
    abort(packer.io.error.bits)
  }
}

/** Emits the selected 4,096-sample UInt16 sequence-byte boundary. */
object EmitCcsdsBasicSequenceBytePackerUInt16B64X64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new CcsdsBasicSequenceBytePacker(63, 64, 65792, 16),
    Array(
      "--target-dir",
      "build/ccsds_basic_sequence_byte_packer_uint16_b64_x64"))
}
