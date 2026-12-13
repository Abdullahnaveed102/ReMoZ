/*
 * ReMoZ | lz4 | Lz4TokenSequenceAdapter
 *
 * - Inputs: cfg (FrameCommand), in (LzToken).
 * - Outputs: out (Lz4Sequence), error (StreamStatus).
 */

package modularhwcomp.formats.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Coalesces format-neutral LZ tokens into standard LZ4 sequences.
  *
  * Shared tokenizers deliberately emit literals and matches independently.
  * LZ4 instead encodes each record as a literal run followed by an optional
  * match, and only the final record may omit that match. This adapter is the
  * narrow format boundary between those two representations.
  */
class Lz4TokenSequenceAdapter(
    val tokenLiteralBytes: Int = 8,
    val maxSequenceLiteralBytes: Int = 64
) extends Module {
  require(tokenLiteralBytes >= 1)
  require(maxSequenceLiteralBytes >= tokenLiteralBytes)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new FrameCommand))
    val in    = Flipped(Decoupled(new LzToken(tokenLiteralBytes)))
    val out   = Decoupled(new Lz4Sequence(maxSequenceLiteralBytes))
    val error = Valid(StreamStatus())
  })

  val activeReg         = RegInit(false.B)
  val sourceBytesReg    = RegInit(0.U(64.W))
  val inputKnownReg     = RegInit(false.B)
  val expectedTokensReg = RegInit(0.U(64.W))
  val tokenCountReg     = RegInit(0.U(64.W))
  val sequenceCountReg  = RegInit(0.U(64.W))
  val reconstructedReg  = RegInit(0.U(64.W))
  val literalDataReg    = RegInit(0.U((maxSequenceLiteralBytes * 8).W))
  val literalLengthReg  =
    RegInit(0.U(log2Ceil(maxSequenceLiteralBytes + 1).W))
  val outReg            = Reg(new Lz4Sequence(maxSequenceLiteralBytes))
  val outValidReg       = RegInit(false.B)
  val errorValidReg     = RegInit(false.B)
  val errorBitsReg      = RegInit(StreamStatus.Success)

  io.cfg.ready  := !activeReg && !outValidReg
  io.in.ready   := activeReg && !outValidReg
  io.out.valid  := outValidReg
  io.out.bits   := outReg
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.elementBits === 8.U && !io.cfg.bits.signedData

    sourceBytesReg    := io.cfg.bits.sourceItemCount
    inputKnownReg     := io.cfg.bits.inputCountKnown
    expectedTokensReg := io.cfg.bits.inputItemCount
    tokenCountReg     := 0.U
    sequenceCountReg  := 0.U
    reconstructedReg  := 0.U
    literalDataReg    := 0.U
    literalLengthReg  := 0.U

    when(!supported) {
      activeReg       := false.B
      errorValidReg   := true.B
      errorBitsReg    := StreamStatus.UnsupportedConfig
    }.elsewhen(io.cfg.bits.sourceItemCount === 0.U) {
      val tokenCountValid = !io.cfg.bits.inputCountKnown ||
        io.cfg.bits.inputItemCount === 0.U
      when(tokenCountValid) {
        activeReg            := false.B
        outReg.literalData   := 0.U
        outReg.literalLength := 0.U
        outReg.hasMatch      := false.B
        outReg.offset        := 0.U
        outReg.matchLength   := 0.U
        outReg.frameStart    := true.B
        outReg.frameEnd      := true.B
        outValidReg          := true.B
      }.otherwise {
        activeReg       := false.B
        errorValidReg   := true.B
        errorBitsReg    := StreamStatus.LengthMismatch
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
    val mergedLiteralLength = literalLengthReg +& io.in.bits.literalLength

    val literalPaddingInvalid = (0 until tokenLiteralBytes).map { index =>
      index.U >= io.in.bits.literalLength &&
        io.in.bits.literalData(8 * index + 7, 8 * index).orR
    }.reduce(_ || _)
    val literalInvalid = isLiteral && (
      io.in.bits.literalLength === 0.U ||
      io.in.bits.literalLength > tokenLiteralBytes.U ||
      io.in.bits.offset =/= 0.U ||
      io.in.bits.matchLength =/= 0.U ||
      literalPaddingInvalid ||
      mergedLiteralLength > maxSequenceLiteralBytes.U
    )
    val matchInvalid = !isLiteral && (
      io.in.bits.literalData =/= 0.U ||
      io.in.bits.literalLength =/= 0.U ||
      io.in.bits.offset === 0.U ||
      io.in.bits.offset > 65535.U ||
      io.in.bits.offset > reconstructedReg ||
      io.in.bits.matchLength < 4.U
    )
    val markersInvalid =
      io.in.bits.frameStart =/= (tokenCountReg === 0.U)
    val lengthInvalid = projected(64) ||
      projected(63, 0) > sourceBytesReg ||
      (io.in.bits.frameEnd =/= (projected(63, 0) === sourceBytesReg))
    val countInvalid = inputKnownReg && (
      nextTokenCount > expectedTokensReg ||
      (io.in.bits.frameEnd && nextTokenCount =/= expectedTokensReg) ||
      (!io.in.bits.frameEnd && nextTokenCount === expectedTokensReg)
    )
    val terminalLiteralInvalid = isLiteral && !io.in.bits.frameEnd &&
      projected(63, 0) === sourceBytesReg
    val invalid = literalInvalid || matchInvalid || markersInvalid ||
      lengthInvalid || countInvalid || terminalLiteralInvalid

    when(invalid) {
      activeReg        := false.B
      outValidReg      := false.B
      literalDataReg   := 0.U
      literalLengthReg := 0.U
      errorValidReg    := true.B
      errorBitsReg     := Mux(
        mergedLiteralLength > maxSequenceLiteralBytes.U,
        StreamStatus.CapacityExceeded,
        Mux(matchInvalid, StreamStatus.MalformedStream,
          Mux(lengthInvalid || countInvalid,
            StreamStatus.LengthMismatch, StreamStatus.ProtocolViolation))
      )
    }.otherwise {
      tokenCountReg    := nextTokenCount
      reconstructedReg := projected(63, 0)

      when(isLiteral) {
        val shifted = io.in.bits.literalData <<
          (literalLengthReg << 3)
        val merged = literalDataReg | shifted
        literalDataReg   := merged
        literalLengthReg := mergedLiteralLength

        when(io.in.bits.frameEnd) {
          outReg.literalData   := merged
          outReg.literalLength := mergedLiteralLength
          outReg.hasMatch      := false.B
          outReg.offset        := 0.U
          outReg.matchLength   := 0.U
          outReg.frameStart    := sequenceCountReg === 0.U
          outReg.frameEnd      := true.B
          outValidReg          := true.B
          activeReg            := false.B
          literalDataReg       := 0.U
          literalLengthReg     := 0.U
          sequenceCountReg     := sequenceCountReg + 1.U
        }
      }.otherwise {
        outReg.literalData   := literalDataReg
        outReg.literalLength := literalLengthReg
        outReg.hasMatch      := true.B
        outReg.offset        := io.in.bits.offset(15, 0)
        outReg.matchLength   := io.in.bits.matchLength
        outReg.frameStart    := sequenceCountReg === 0.U
        outReg.frameEnd      := io.in.bits.frameEnd
        outValidReg          := true.B
        literalDataReg       := 0.U
        literalLengthReg     := 0.U
        sequenceCountReg     := sequenceCountReg + 1.U
        when(io.in.bits.frameEnd) {
          activeReg := false.B
        }
      }
    }
  }
}

object EmitLz4TokenSequenceAdapter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4TokenSequenceAdapter(8, 64),
    Array("--target-dir", "build/lz4_token_sequence_adapter")
  )
}
