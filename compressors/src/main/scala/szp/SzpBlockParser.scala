/*
 * ReMoZ | szp | SzpBlockParser
 *
 * - Inputs: cfg (SzpBlockParseConfig), in (ByteBeat).
 * - Outputs: out (SzpPackedBlock), error (StreamStatus).
 */

package modularhwcomp.formats.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Count-driven validating parser for SZp width/sign/magnitude block records. */
class SzpBlockParser(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val maxSignBytes = (maxBlockSize + 7) / 8
  private val maxMagnitudeBytes = maxBlockSize * 4
  private val signIndexBits = math.max(1, log2Ceil(maxSignBytes))
  private val magnitudeIndexBits = math.max(1, log2Ceil(maxMagnitudeBytes))
  private val sIdle :: sWidth :: sSigns :: sMagnitudes :: sOutput :: Nil = Enum(5)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new SzpBlockParseConfig(maxBlockSize)))
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new SzpPackedBlock(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  val stateReg = RegInit(sIdle)
  val configuredReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val blockSizeReg = RegInit(0.U(log2Ceil(maxBlockSize + 1).W))
  val remainingReg = RegInit(0.U(64.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val itemCountReg = RegInit(0.U(log2Ceil(maxBlockSize + 1).W))
  val lastBlockReg = RegInit(false.B)
  val bitWidthReg = RegInit(0.U(6.W))
  val signBytesReg = RegInit(0.U(log2Ceil(maxSignBytes + 1).W))
  val magnitudeBytesReg = RegInit(0.U(log2Ceil(maxMagnitudeBytes + 1).W))
  val signIndexReg = RegInit(0.U(signIndexBits.W))
  val magnitudeIndexReg = RegInit(0.U(magnitudeIndexBits.W))
  val signPayloadReg = RegInit(0.U((maxSignBytes * 8).W))
  val magnitudePayloadReg = RegInit(0.U((maxMagnitudeBytes * 8).W))
  val outReg = Reg(new SzpPackedBlock(maxBlockSize))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val finalSign = signIndexReg === (signBytesReg - 1.U)
  val finalMagnitude = magnitudeIndexReg === (magnitudeBytesReg - 1.U)
  val completedSigns = signPayloadReg | (byte.asUInt << (signIndexReg << 3))
  val completedMagnitudes = magnitudePayloadReg |
    (byte.asUInt << (magnitudeIndexReg << 3))
  val finalRecordByte = (stateReg === sWidth && byte === 0.U) ||
    (stateReg === sMagnitudes && finalMagnitude)
  val prematureEnd = io.in.bits.frameEnd && !finalRecordByte
  val wrongFinalMarker = finalRecordByte && (io.in.bits.frameEnd =/= lastBlockReg)
  val badWidth = stateReg === sWidth && byte > 32.U
  val signRemainder = itemCountReg(2, 0)
  val badSignPadding = stateReg === sSigns && finalSign && signRemainder =/= 0.U &&
    (byte & ("hff".U >> signRemainder)).orR
  val magnitudeRemainder = (itemCountReg * bitWidthReg)(2, 0)
  val badMagnitudePadding = stateReg === sMagnitudes && finalMagnitude &&
    magnitudeRemainder =/= 0.U && (byte & ("hff".U >> magnitudeRemainder)).orR
  val malformed = io.in.bits.nBytes =/= 1.U || io.in.bits.frameStart ||
    prematureEnd || wrongFinalMarker || badWidth || badSignPadding || badMagnitudePadding

  io.cfg.ready   := !configuredReg && stateReg === sIdle && !outValidReg
  io.in.ready    := configuredReg && !outValidReg && stateReg =/= sOutput
  io.out.valid   := outValidReg
  io.out.bits    := outReg
  io.error.valid := errorValidReg
  io.error.bits  := StreamStatus.MalformedStream
  errorValidReg  := false.B

  when(io.cfg.fire) {
    assert(io.cfg.bits.sourceItemCount >= 2.U)
    assert(io.cfg.bits.blockSize >= 1.U && io.cfg.bits.blockSize <= maxBlockSize.U)
    val deltas = io.cfg.bits.sourceItemCount - 1.U
    val firstCount = Mux(deltas > io.cfg.bits.blockSize,
      io.cfg.bits.blockSize, deltas(log2Ceil(maxBlockSize + 1) - 1, 0))
    configuredReg := true.B
    frameIdReg := io.cfg.bits.frameId
    blockSizeReg := io.cfg.bits.blockSize
    remainingReg := deltas
    blockIndexReg := 0.U
    itemCountReg := firstCount
    lastBlockReg := deltas <= io.cfg.bits.blockSize
    stateReg := sWidth
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(outReg.tag.lastBlock) {
      configuredReg := false.B
      stateReg := sIdle
      remainingReg := 0.U
      blockIndexReg := 0.U
    }.otherwise {
      val nextRemaining = remainingReg - itemCountReg
      val nextCount = Mux(nextRemaining > blockSizeReg,
        blockSizeReg, nextRemaining(log2Ceil(maxBlockSize + 1) - 1, 0))
      remainingReg := nextRemaining
      blockIndexReg := blockIndexReg + 1.U
      itemCountReg := nextCount
      lastBlockReg := nextRemaining <= blockSizeReg
      stateReg := sWidth
    }
  }

  when(io.in.fire) {
    when(malformed) {
      configuredReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
      stateReg := sIdle
    }.otherwise {
      switch(stateReg) {
        is(sWidth) {
          bitWidthReg := byte
          signPayloadReg := 0.U
          magnitudePayloadReg := 0.U
          signIndexReg := 0.U
          magnitudeIndexReg := 0.U
          when(byte === 0.U) {
            outReg.tag.frameId := frameIdReg
            outReg.tag.blockIndex := blockIndexReg
            outReg.tag.itemCount := itemCountReg
            outReg.tag.lastBlock := lastBlockReg
            outReg.bitWidth := 0.U
            outReg.signBytes := 0.U
            outReg.signPayload := 0.U
            outReg.magnitudeBytes := 0.U
            outReg.magnitudePayload := 0.U
            outValidReg := true.B
            stateReg := sOutput
          }.otherwise {
            signBytesReg := (itemCountReg +& 7.U) >> 3
            magnitudeBytesReg := (itemCountReg * byte +& 7.U) >> 3
            stateReg := sSigns
          }
        }
        is(sSigns) {
          signPayloadReg := completedSigns
          when(finalSign) {
            signIndexReg := 0.U
            stateReg := sMagnitudes
          }.otherwise { signIndexReg := signIndexReg + 1.U }
        }
        is(sMagnitudes) {
          magnitudePayloadReg := completedMagnitudes
          when(finalMagnitude) {
            outReg.tag.frameId := frameIdReg
            outReg.tag.blockIndex := blockIndexReg
            outReg.tag.itemCount := itemCountReg
            outReg.tag.lastBlock := lastBlockReg
            outReg.bitWidth := bitWidthReg
            outReg.signBytes := signBytesReg
            outReg.signPayload := signPayloadReg
            outReg.magnitudeBytes := magnitudeBytesReg
            outReg.magnitudePayload := completedMagnitudes
            outValidReg := true.B
            magnitudeIndexReg := 0.U
            stateReg := sOutput
          }.otherwise { magnitudeIndexReg := magnitudeIndexReg + 1.U }
        }
      }
    }
  }
}

object EmitSzpBlockParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpBlockParser(64),
    Array("--target-dir", "build/szp_block_parser")
  )
}
