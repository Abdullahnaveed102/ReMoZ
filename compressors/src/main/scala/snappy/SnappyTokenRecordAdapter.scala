/*
 * ReMoZ | snappy | SnappyTokenRecordAdapter
 *
 * - Inputs: cfg (FrameCommand), in (LzToken).
 * - Outputs: out (SnappyRecord), error (StreamStatus).
 */

package modularhwcomp.formats.snappy

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Maps format-neutral LZ tokens to physical Snappy literal/copy records.
  *
  * Literals pass through without LZ4-style coalescing. Matches are split into
  * at most 64-byte chunks and each chunk selects COPY_1, COPY_2, or COPY_4 from
  * its length and offset. Match search remains entirely outside this module.
  */
class SnappyTokenRecordAdapter(
    val tokenLiteralBytes: Int = 8,
    val maxRecordLiteralBytes: Int = 64
) extends Module {
  require(tokenLiteralBytes >= 1)
  require(maxRecordLiteralBytes >= tokenLiteralBytes)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new FrameCommand))
    val in    = Flipped(Decoupled(new LzToken(tokenLiteralBytes)))
    val out   = Decoupled(new SnappyRecord(maxRecordLiteralBytes))
    val error = Valid(StreamStatus())
  })

  val activeReg         = RegInit(false.B)
  val sourceBytesReg    = RegInit(0.U(64.W))
  val inputKnownReg     = RegInit(false.B)
  val expectedTokensReg = RegInit(0.U(64.W))
  val tokenCountReg     = RegInit(0.U(64.W))
  val reconstructedReg  = RegInit(0.U(64.W))
  val matchOffsetReg    = RegInit(0.U(32.W))
  val matchRemainingReg = RegInit(0.U(32.W))
  val matchFrameEndReg  = RegInit(false.B)
  val outReg            = Reg(new SnappyRecord(maxRecordLiteralBytes))
  val outValidReg       = RegInit(false.B)
  val errorValidReg     = RegInit(false.B)
  val errorBitsReg      = RegInit(StreamStatus.Success)

  def copyKind(offset: UInt, length: UInt): SnappyRecordKind.Type =
    Mux(
      offset < 2048.U && length >= 4.U && length <= 11.U,
      SnappyRecordKind.Copy1,
      Mux(offset <= 65535.U, SnappyRecordKind.Copy2, SnappyRecordKind.Copy4)
    )

  io.cfg.ready := !activeReg && !outValidReg &&
    matchRemainingReg === 0.U
  io.in.ready  := activeReg && !outValidReg &&
    matchRemainingReg === 0.U
  io.out.valid := outValidReg
  io.out.bits  := outReg
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  errorValidReg := false.B

  when(io.cfg.fire) {
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.sourceItemCount <= "hffffffff".U &&
      io.cfg.bits.elementBits === 8.U && !io.cfg.bits.signedData

    sourceBytesReg    := io.cfg.bits.sourceItemCount
    inputKnownReg     := io.cfg.bits.inputCountKnown
    expectedTokensReg := io.cfg.bits.inputItemCount
    tokenCountReg     := 0.U
    reconstructedReg  := 0.U
    matchRemainingReg := 0.U
    outValidReg       := false.B

    when(!supported) {
      activeReg      := false.B
      errorValidReg  := true.B
      errorBitsReg   := StreamStatus.UnsupportedConfig
    }.elsewhen(io.cfg.bits.sourceItemCount === 0.U) {
      activeReg := false.B
      when(io.cfg.bits.inputCountKnown &&
          io.cfg.bits.inputItemCount =/= 0.U) {
        errorValidReg := true.B
        errorBitsReg  := StreamStatus.LengthMismatch
      }
    }.otherwise {
      activeReg := true.B
    }
  }

  when(io.in.fire) {
    val isLiteral = io.in.bits.kind === LzTokenKind.Literal
    val tokenLength = Mux(
      isLiteral,
      io.in.bits.literalLength,
      io.in.bits.matchLength
    )
    val nextTokenCount = tokenCountReg + 1.U
    val projected = reconstructedReg +& tokenLength
    val literalPaddingInvalid = (0 until tokenLiteralBytes).map { index =>
      index.U >= io.in.bits.literalLength &&
        io.in.bits.literalData(8 * index + 7, 8 * index).orR
    }.reduce(_ || _)
    val literalInvalid = isLiteral && (
      io.in.bits.literalLength === 0.U ||
      io.in.bits.literalLength > tokenLiteralBytes.U ||
      io.in.bits.offset =/= 0.U ||
      io.in.bits.matchLength =/= 0.U ||
      literalPaddingInvalid
    )
    val matchInvalid = !isLiteral && (
      io.in.bits.literalData =/= 0.U ||
      io.in.bits.literalLength =/= 0.U ||
      io.in.bits.offset === 0.U ||
      io.in.bits.offset > reconstructedReg ||
      io.in.bits.matchLength === 0.U
    )
    val markerInvalid =
      io.in.bits.frameStart =/= (tokenCountReg === 0.U)
    val lengthInvalid = projected(64) ||
      projected(63, 0) > sourceBytesReg ||
      (io.in.bits.frameEnd =/= (projected(63, 0) === sourceBytesReg))
    val countInvalid = inputKnownReg && (
      nextTokenCount > expectedTokensReg ||
      (io.in.bits.frameEnd && nextTokenCount =/= expectedTokensReg) ||
      (!io.in.bits.frameEnd && nextTokenCount === expectedTokensReg)
    )
    val invalid = literalInvalid || matchInvalid || markerInvalid ||
      lengthInvalid || countInvalid

    when(invalid) {
      activeReg         := false.B
      outValidReg       := false.B
      matchRemainingReg := 0.U
      errorValidReg     := true.B
      errorBitsReg      := Mux(
        lengthInvalid || countInvalid,
        StreamStatus.LengthMismatch,
        Mux(markerInvalid, StreamStatus.ProtocolViolation,
          StreamStatus.MalformedStream)
      )
    }.otherwise {
      tokenCountReg    := nextTokenCount
      reconstructedReg := projected(63, 0)

      when(isLiteral) {
        outReg.kind          := SnappyRecordKind.Literal
        outReg.literalData   := io.in.bits.literalData
        outReg.literalLength := io.in.bits.literalLength
        outReg.offset        := 0.U
        outReg.copyLength    := 0.U
        outReg.frameStart    := tokenCountReg === 0.U
        outReg.frameEnd      := io.in.bits.frameEnd
        outValidReg          := true.B
      }.otherwise {
        val firstChunk = Mux(
          io.in.bits.matchLength > 64.U,
          64.U,
          io.in.bits.matchLength
        )
        outReg.kind          := copyKind(io.in.bits.offset, firstChunk)
        outReg.literalData   := 0.U
        outReg.literalLength := 0.U
        outReg.offset        := io.in.bits.offset
        outReg.copyLength    := firstChunk
        outReg.frameStart    := tokenCountReg === 0.U
        outReg.frameEnd      := io.in.bits.frameEnd &&
          io.in.bits.matchLength <= 64.U
        outValidReg          := true.B
        matchOffsetReg       := io.in.bits.offset
        matchRemainingReg    := io.in.bits.matchLength - firstChunk
        matchFrameEndReg     := io.in.bits.frameEnd
      }

      when(io.in.bits.frameEnd) {
        activeReg := false.B
      }
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(matchRemainingReg =/= 0.U) {
      val nextChunk = Mux(matchRemainingReg > 64.U, 64.U, matchRemainingReg)
      outReg.kind          := copyKind(matchOffsetReg, nextChunk)
      outReg.literalData   := 0.U
      outReg.literalLength := 0.U
      outReg.offset        := matchOffsetReg
      outReg.copyLength    := nextChunk
      outReg.frameStart    := false.B
      outReg.frameEnd      := matchFrameEndReg &&
        matchRemainingReg <= 64.U
      outValidReg          := true.B
      matchRemainingReg    := matchRemainingReg - nextChunk
    }
  }
}

object EmitSnappyTokenRecordAdapter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyTokenRecordAdapter(8, 64),
    Array("--target-dir", "build/snappy_token_record_adapter")
  )
}
