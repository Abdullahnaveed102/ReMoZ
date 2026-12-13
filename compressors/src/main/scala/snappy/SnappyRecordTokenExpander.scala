/*
 * ReMoZ | snappy | SnappyRecordTokenExpander
 *
 * - Inputs: cfg (FrameCommand), in (SnappyRecord).
 * - Outputs: out (LzToken), error (StreamStatus).
 */

package modularhwcomp.formats.snappy

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Converts decoded Snappy records back to format-neutral LZ tokens.
  *
  * Large literal records are split into bounded shared literal tokens. Every
  * COPY record becomes one match token; physical COPY width is validated here
  * but does not leak into the shared history-replay contract.
  */
class SnappyRecordTokenExpander(
    val maxRecordLiteralBytes: Int = 64,
    val tokenLiteralBytes: Int = 8
) extends Module {
  require(maxRecordLiteralBytes >= tokenLiteralBytes)
  require(tokenLiteralBytes >= 1)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new FrameCommand))
    val in    = Flipped(Decoupled(new SnappyRecord(maxRecordLiteralBytes)))
    val out   = Decoupled(new LzToken(tokenLiteralBytes))
    val error = Valid(StreamStatus())
  })

  val activeReg           = RegInit(false.B)
  val sourceBytesReg      = RegInit(0.U(64.W))
  val recordCountReg      = RegInit(0.U(64.W))
  val tokenCountReg       = RegInit(0.U(64.W))
  val reconstructedReg    = RegInit(0.U(64.W))
  val literalDataReg      = RegInit(0.U((maxRecordLiteralBytes * 8).W))
  val literalIndexReg     =
    RegInit(0.U(log2Ceil(maxRecordLiteralBytes + 1).W))
  val literalRemainingReg =
    RegInit(0.U(log2Ceil(maxRecordLiteralBytes + 1).W))
  val literalFrameEndReg  = RegInit(false.B)
  val outReg              = Reg(new LzToken(tokenLiteralBytes))
  val outValidReg         = RegInit(false.B)
  val errorValidReg       = RegInit(false.B)
  val errorBitsReg        = RegInit(StreamStatus.Success)

  io.cfg.ready := !activeReg && !outValidReg &&
    literalRemainingReg === 0.U
  io.in.ready  := activeReg && !outValidReg &&
    literalRemainingReg === 0.U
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

    sourceBytesReg      := io.cfg.bits.sourceItemCount
    recordCountReg      := 0.U
    tokenCountReg       := 0.U
    reconstructedReg    := 0.U
    literalIndexReg     := 0.U
    literalRemainingReg := 0.U
    outValidReg         := false.B

    when(supported) {
      activeReg := io.cfg.bits.sourceItemCount =/= 0.U
    }.otherwise {
      activeReg      := false.B
      errorValidReg  := true.B
      errorBitsReg   := StreamStatus.UnsupportedConfig
    }
  }

  when(io.in.fire) {
    val isLiteral = io.in.bits.kind === SnappyRecordKind.Literal
    val isCopy1   = io.in.bits.kind === SnappyRecordKind.Copy1
    val isCopy2   = io.in.bits.kind === SnappyRecordKind.Copy2
    val isCopy4   = io.in.bits.kind === SnappyRecordKind.Copy4
    val recordLength = Mux(
      isLiteral,
      io.in.bits.literalLength,
      io.in.bits.copyLength
    )
    val projected = reconstructedReg +& recordLength
    val literalPaddingInvalid = (0 until maxRecordLiteralBytes).map { index =>
      index.U >= io.in.bits.literalLength &&
        io.in.bits.literalData(8 * index + 7, 8 * index).orR
    }.reduce(_ || _)
    val literalInvalid = isLiteral && (
      io.in.bits.literalLength === 0.U ||
      io.in.bits.literalLength > maxRecordLiteralBytes.U ||
      io.in.bits.offset =/= 0.U ||
      io.in.bits.copyLength =/= 0.U ||
      literalPaddingInvalid
    )
    val copyCommonInvalid = !isLiteral && (
      io.in.bits.literalData =/= 0.U ||
      io.in.bits.literalLength =/= 0.U ||
      io.in.bits.offset === 0.U ||
      io.in.bits.offset > reconstructedReg ||
      io.in.bits.copyLength === 0.U ||
      io.in.bits.copyLength > 64.U
    )
    val copyFormInvalid =
      (isCopy1 && (
        io.in.bits.offset >= 2048.U ||
        io.in.bits.copyLength < 4.U ||
        io.in.bits.copyLength > 11.U
      )) ||
      (isCopy2 && io.in.bits.offset > 65535.U) ||
      !(isLiteral || isCopy1 || isCopy2 || isCopy4)
    val markerInvalid =
      io.in.bits.frameStart =/= (recordCountReg === 0.U)
    val lengthInvalid = projected(64) ||
      projected(63, 0) > sourceBytesReg ||
      (io.in.bits.frameEnd =/= (projected(63, 0) === sourceBytesReg))
    val invalid = literalInvalid || copyCommonInvalid ||
      copyFormInvalid || markerInvalid || lengthInvalid

    when(invalid) {
      activeReg           := false.B
      outValidReg         := false.B
      literalRemainingReg := 0.U
      errorValidReg       := true.B
      errorBitsReg        := Mux(
        lengthInvalid,
        StreamStatus.LengthMismatch,
        Mux(markerInvalid, StreamStatus.ProtocolViolation,
          StreamStatus.MalformedStream)
      )
    }.otherwise {
      recordCountReg   := recordCountReg + 1.U
      reconstructedReg := projected(63, 0)

      when(isLiteral) {
        val firstChunk = Mux(
          io.in.bits.literalLength > tokenLiteralBytes.U,
          tokenLiteralBytes.U,
          io.in.bits.literalLength
        )
        outReg.kind          := LzTokenKind.Literal
        outReg.literalData   := io.in.bits.literalData
        outReg.literalLength := firstChunk
        outReg.offset        := 0.U
        outReg.matchLength   := 0.U
        outReg.frameStart    := tokenCountReg === 0.U
        outReg.frameEnd      := io.in.bits.frameEnd &&
          io.in.bits.literalLength <= tokenLiteralBytes.U
        outValidReg          := true.B
        literalDataReg       := io.in.bits.literalData
        literalIndexReg      := firstChunk
        literalRemainingReg  := io.in.bits.literalLength - firstChunk
        literalFrameEndReg   := io.in.bits.frameEnd
      }.otherwise {
        outReg.kind          := LzTokenKind.Match
        outReg.literalData   := 0.U
        outReg.literalLength := 0.U
        outReg.offset        := io.in.bits.offset
        outReg.matchLength   := io.in.bits.copyLength
        outReg.frameStart    := tokenCountReg === 0.U
        outReg.frameEnd      := io.in.bits.frameEnd
        outValidReg          := true.B
      }

      when(io.in.bits.frameEnd) {
        activeReg := false.B
      }
    }
  }

  when(io.out.fire) {
    outValidReg   := false.B
    tokenCountReg := tokenCountReg + 1.U
    when(literalRemainingReg =/= 0.U) {
      val nextChunk = Mux(
        literalRemainingReg > tokenLiteralBytes.U,
        tokenLiteralBytes.U,
        literalRemainingReg
      )
      outReg.kind := LzTokenKind.Literal
      outReg.literalData :=
        literalDataReg >> (literalIndexReg << 3)
      outReg.literalLength := nextChunk
      outReg.offset        := 0.U
      outReg.matchLength   := 0.U
      outReg.frameStart    := false.B
      outReg.frameEnd      := literalFrameEndReg &&
        literalRemainingReg <= tokenLiteralBytes.U
      outValidReg          := true.B
      literalIndexReg      := literalIndexReg + nextChunk
      literalRemainingReg  := literalRemainingReg - nextChunk
    }
  }
}

object EmitSnappyRecordTokenExpander extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyRecordTokenExpander(64, 8),
    Array("--target-dir", "build/snappy_record_token_expander")
  )
}
