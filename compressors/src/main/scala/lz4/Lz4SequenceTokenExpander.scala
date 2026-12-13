/*
 * ReMoZ | lz4 | Lz4SequenceTokenExpander
 *
 * - Inputs: cfg (FrameCommand), in (Lz4Sequence).
 * - Outputs: out (LzToken), error (StreamStatus).
 */

package modularhwcomp.formats.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Expands semantic LZ4 sequences back into format-neutral LZ tokens.
  *
  * Literal runs are split into bounded chunks suitable for the shared history
  * replay module. Match records remain a single token, including overlapping
  * copies. The zero-byte terminal sequence for an empty LZ4 block is consumed
  * without inventing a zero-length shared token.
  */
class Lz4SequenceTokenExpander(
    val maxSequenceLiteralBytes: Int = 64,
    val tokenLiteralBytes: Int = 8,
    val registerInputValidation: Boolean = false
) extends Module {
  require(maxSequenceLiteralBytes >= tokenLiteralBytes)
  require(tokenLiteralBytes >= 1)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new FrameCommand))
    val in    = Flipped(Decoupled(new Lz4Sequence(maxSequenceLiteralBytes)))
    val out   = Decoupled(new LzToken(tokenLiteralBytes))
    val error = Valid(StreamStatus())
  })

  val activeReg         = RegInit(false.B)
  val sequenceActiveReg = RegInit(false.B)
  val sequencePendingReg = RegInit(false.B)
  val sourceBytesReg    = RegInit(0.U(64.W))
  val sequenceCountReg  = RegInit(0.U(64.W))
  val reconstructedReg  = RegInit(0.U(64.W))
  val tokenCountReg     = RegInit(0.U(64.W))
  val sequenceReg       = Reg(new Lz4Sequence(maxSequenceLiteralBytes))
  val literalIndexReg   =
    RegInit(0.U(log2Ceil(maxSequenceLiteralBytes + 1).W))
  val errorValidReg     = RegInit(false.B)
  val errorBitsReg      = RegInit(StreamStatus.Success)

  val literalRemaining = sequenceReg.literalLength - literalIndexReg
  val chunkLength = Mux(
    literalRemaining > tokenLiteralBytes.U,
    tokenLiteralBytes.U,
    literalRemaining
  )
  val emittingLiteral = sequenceActiveReg &&
    literalIndexReg < sequenceReg.literalLength
  val emittingMatch = sequenceActiveReg &&
    literalIndexReg === sequenceReg.literalLength &&
    sequenceReg.hasMatch
  val finalLiteralChunk = literalIndexReg + chunkLength ===
    sequenceReg.literalLength

  io.cfg.ready := !activeReg && !sequenceActiveReg && !sequencePendingReg
  io.in.ready  := activeReg && !sequenceActiveReg && !sequencePendingReg
  io.out.valid := emittingLiteral || emittingMatch
  io.out.bits.kind := Mux(
    emittingLiteral,
    LzTokenKind.Literal,
    LzTokenKind.Match
  )
  io.out.bits.literalData := Mux(
    emittingLiteral,
    sequenceReg.literalData >> (literalIndexReg << 3),
    0.U
  )
  io.out.bits.literalLength := Mux(emittingLiteral, chunkLength, 0.U)
  io.out.bits.offset := Mux(emittingMatch, sequenceReg.offset, 0.U)
  io.out.bits.matchLength := Mux(
    emittingMatch,
    sequenceReg.matchLength,
    0.U
  )
  io.out.bits.frameStart := tokenCountReg === 0.U
  io.out.bits.frameEnd := sequenceReg.frameEnd &&
    Mux(sequenceReg.hasMatch, emittingMatch, finalLiteralChunk)
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  errorValidReg := false.B

  when(io.cfg.fire) {
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.elementBits === 8.U && !io.cfg.bits.signedData
    sourceBytesReg    := io.cfg.bits.sourceItemCount
    sequenceCountReg  := 0.U
    reconstructedReg  := 0.U
    tokenCountReg     := 0.U
    sequenceActiveReg := false.B
    sequencePendingReg := false.B
    when(supported) {
      activeReg := true.B
    }.otherwise {
      activeReg       := false.B
      errorValidReg   := true.B
      errorBitsReg    := StreamStatus.UnsupportedConfig
    }
  }

  private def acceptSequence(sequence: Lz4Sequence): Unit = {
    val literalPaddingInvalid = (0 until maxSequenceLiteralBytes).map { index =>
      index.U >= sequence.literalLength &&
        sequence.literalData(8 * index + 7, 8 * index).orR
    }.reduce(_ || _)
    val matchInvalid = Mux(
      sequence.hasMatch,
      sequence.offset === 0.U || sequence.matchLength < 4.U,
      sequence.offset =/= 0.U || sequence.matchLength =/= 0.U
    )
    val emptyInvalid = sequence.literalLength === 0.U &&
      !sequence.hasMatch &&
      !(sequence.frameStart && sequence.frameEnd &&
        sourceBytesReg === 0.U)
    val projected = reconstructedReg +&
      sequence.literalLength +&
      Mux(sequence.hasMatch, sequence.matchLength, 0.U)
    val markersInvalid =
      sequence.frameStart =/= (sequenceCountReg === 0.U) ||
      (sequence.frameEnd =/= (projected === sourceBytesReg))
    val invalid = sequence.literalLength > maxSequenceLiteralBytes.U ||
      literalPaddingInvalid || matchInvalid || emptyInvalid ||
      projected > sourceBytesReg || markersInvalid

    when(invalid) {
      activeReg         := false.B
      sequenceActiveReg := false.B
      errorValidReg     := true.B
      errorBitsReg      := Mux(
        projected > sourceBytesReg || markersInvalid,
        StreamStatus.LengthMismatch,
        StreamStatus.MalformedStream
      )
    }.otherwise {
      if (!registerInputValidation) {
        sequenceReg := sequence
      }
      literalIndexReg   := 0.U
      sequenceCountReg  := sequenceCountReg + 1.U
      reconstructedReg  := projected

      when(sequence.literalLength === 0.U && !sequence.hasMatch) {
        activeReg         := false.B
        sequenceActiveReg := false.B
      }.otherwise {
        sequenceActiveReg := true.B
      }
    }
  }

  if (registerInputValidation) {
    when(io.in.fire) {
      sequenceReg        := io.in.bits
      sequencePendingReg := true.B
    }
    when(sequencePendingReg) {
      sequencePendingReg := false.B
      acceptSequence(sequenceReg)
    }
  } else {
    when(io.in.fire) {
      acceptSequence(io.in.bits)
    }
  }

  when(io.out.fire) {
    tokenCountReg := tokenCountReg + 1.U
    when(emittingLiteral) {
      literalIndexReg := literalIndexReg + chunkLength
      when(finalLiteralChunk && !sequenceReg.hasMatch) {
        sequenceActiveReg := false.B
        when(sequenceReg.frameEnd) {
          activeReg := false.B
        }
      }
    }.otherwise {
      sequenceActiveReg := false.B
      when(sequenceReg.frameEnd) {
        activeReg := false.B
      }
    }
  }
}

object EmitLz4SequenceTokenExpander extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SequenceTokenExpander(64, 8),
    Array("--target-dir", "build/lz4_sequence_token_expander")
  )
}
