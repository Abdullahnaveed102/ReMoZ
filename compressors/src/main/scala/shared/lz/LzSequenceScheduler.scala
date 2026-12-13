/*
 * ReMoZ | shared / lz | LzSequenceScheduler
 *
 * - Inputs: cfg (LzGreedyConfig), in (LzSequenceDecision), sourceReadData (UInt),
 *   sourceReadValid (Bool).
 * - Outputs: sourceReadAddress, sourceReadEnable, out, done, error.
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Converts ordered greedy decisions into canonical literal and match tokens.
  *
  * Literal gaps and the final tail are read from immutable external source
  * storage and split into bounded tokens. Match records are never merged with
  * literals, which keeps the shared carrier independent of LZ4 or Snappy byte
  * layout. The last semantic token alone receives frameEnd.
  */
class LzSequenceScheduler(
    val maxFrameBytes: Int = 64,
    val maxLiteralBytes: Int = 8,
    val minMatchLength: Int = 4,
    val useSynchronousSourceRead: Boolean = false
) extends Module {
  require(maxFrameBytes >= 1)
  require(maxLiteralBytes >= 1)
  require(minMatchLength >= 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new LzGreedyConfig))
    val in  = Flipped(Decoupled(new LzSequenceDecision))

    val sourceReadAddress = Output(UInt(32.W))
    val sourceReadEnable  = Output(Bool())
    val sourceReadData    = Input(UInt(8.W))
    val sourceReadValid   = Input(Bool())

    val out   = Decoupled(new LzToken(maxLiteralBytes))
    val done  = Decoupled(new LzTokenSummary)
    val error = Valid(StreamStatus())
  })

  val sIdle :: sAwaitDecision :: sFillLiteral :: sWaitLiteralRead :: sEmitLiteral :: sEmitMatch :: Nil = Enum(6)
  val stateReg = RegInit(sIdle)

  val frameIdReg = RegInit(0.U(16.W))
  val sourceBytesReg = RegInit(0.U(32.W))
  val anchorReg = RegInit(0.U(32.W))
  val tokenCountReg = RegInit(0.U(32.W))

  val pendingPositionReg = RegInit(0.U(32.W))
  val pendingOffsetReg = RegInit(0.U(32.W))
  val pendingLengthReg = RegInit(0.U(32.W))
  val pendingLastReg = RegInit(false.B)

  val literalCursorReg = RegInit(0.U(32.W))
  val literalEndReg = RegInit(0.U(32.W))
  val literalPayloadReg = RegInit(0.U((maxLiteralBytes * 8).W))
  val literalCountReg = RegInit(0.U(log2Ceil(maxLiteralBytes + 1).W))
  val emitMatchAfterLiteralReg = RegInit(false.B)

  val literalOutReg = Reg(new LzToken(maxLiteralBytes))
  val doneReg = Reg(new LzTokenSummary)
  val doneValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := stateReg === sIdle && !doneValidReg
  io.in.ready := stateReg === sAwaitDecision && !doneValidReg
  io.sourceReadAddress := literalCursorReg
  io.sourceReadEnable := stateReg === sFillLiteral

  io.out.valid := stateReg === sEmitLiteral || stateReg === sEmitMatch
  io.out.bits := literalOutReg
  when(stateReg === sEmitMatch) {
    io.out.bits.kind := LzTokenKind.Match
    io.out.bits.literalData := 0.U
    io.out.bits.literalLength := 0.U
    io.out.bits.offset := pendingOffsetReg
    io.out.bits.matchLength := pendingLengthReg
    io.out.bits.frameStart := tokenCountReg === 0.U
    io.out.bits.frameEnd := pendingLastReg &&
      pendingPositionReg + pendingLengthReg === sourceBytesReg
  }

  io.done.valid := doneValidReg
  io.done.bits := doneReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.done.fire) {
    doneValidReg := false.B
  }

  when(io.cfg.fire) {
    frameIdReg := io.cfg.bits.frameId
    sourceBytesReg := io.cfg.bits.sourceBytes
    anchorReg := 0.U
    tokenCountReg := 0.U
    literalCursorReg := 0.U
    literalEndReg := 0.U
    literalPayloadReg := 0.U
    literalCountReg := 0.U
    emitMatchAfterLiteralReg := false.B

    when(io.cfg.bits.sourceBytes > maxFrameBytes.U) {
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.CapacityExceeded
    }.elsewhen(io.cfg.bits.sourceBytes === 0.U) {
      stateReg := sIdle
      doneReg.frameId := io.cfg.bits.frameId
      doneReg.tokenCount := 0.U
      doneValidReg := true.B
    }.otherwise {
      stateReg := sAwaitDecision
    }
  }

  when(io.in.fire) {
    val matchEndWide = Cat(0.U(1.W), io.in.bits.position) +
      Cat(0.U(1.W), io.in.bits.length)
    val matchEnd = matchEndWide(31, 0)
    val invalidMatch = io.in.bits.matched && (
      io.in.bits.position < anchorReg ||
      io.in.bits.offset === 0.U ||
      io.in.bits.offset > io.in.bits.position ||
      io.in.bits.length < minMatchLength.U ||
      matchEndWide(32) ||
      matchEnd > sourceBytesReg ||
      (matchEnd === sourceBytesReg && !io.in.bits.lastDecision)
    )
    val invalidTerminal = !io.in.bits.matched && (
      !io.in.bits.lastDecision ||
      io.in.bits.position =/= sourceBytesReg ||
      io.in.bits.offset =/= 0.U ||
      io.in.bits.length =/= 0.U
    )

    when(invalidMatch || invalidTerminal) {
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.elsewhen(io.in.bits.matched) {
      pendingPositionReg := io.in.bits.position
      pendingOffsetReg := io.in.bits.offset
      pendingLengthReg := io.in.bits.length
      pendingLastReg := io.in.bits.lastDecision
      literalCursorReg := anchorReg
      literalEndReg := io.in.bits.position
      literalPayloadReg := 0.U
      literalCountReg := 0.U
      emitMatchAfterLiteralReg := true.B
      when(anchorReg < io.in.bits.position) {
        stateReg := sFillLiteral
      }.otherwise {
        stateReg := sEmitMatch
      }
    }.otherwise {
      literalCursorReg := anchorReg
      literalEndReg := sourceBytesReg
      literalPayloadReg := 0.U
      literalCountReg := 0.U
      emitMatchAfterLiteralReg := false.B
      when(anchorReg < sourceBytesReg) {
        stateReg := sFillLiteral
      }.otherwise {
        stateReg := sIdle
        doneReg.frameId := frameIdReg
        doneReg.tokenCount := tokenCountReg
        doneValidReg := true.B
      }
    }
  }

  if (useSynchronousSourceRead) {
    when(stateReg === sFillLiteral) {
      stateReg := sWaitLiteralRead
    }
  }
  val literalByteAvailable = if (useSynchronousSourceRead)
    stateReg === sWaitLiteralRead && io.sourceReadValid
  else stateReg === sFillLiteral

  when(literalByteAvailable) {
    val nextPayload = literalPayloadReg |
      (io.sourceReadData << (literalCountReg << 3))
    val nextCount = literalCountReg + 1.U
    val nextCursor = literalCursorReg + 1.U
    val closesToken = nextCount === maxLiteralBytes.U ||
      nextCursor === literalEndReg

    literalPayloadReg := nextPayload
    literalCountReg := nextCount
    literalCursorReg := nextCursor

    when(closesToken) {
      literalOutReg.kind := LzTokenKind.Literal
      literalOutReg.literalData := nextPayload
      literalOutReg.literalLength := nextCount
      literalOutReg.offset := 0.U
      literalOutReg.matchLength := 0.U
      literalOutReg.frameStart := tokenCountReg === 0.U
      literalOutReg.frameEnd := !emitMatchAfterLiteralReg &&
        nextCursor === sourceBytesReg
      literalPayloadReg := 0.U
      literalCountReg := 0.U
      stateReg := sEmitLiteral
    }.elsewhen(useSynchronousSourceRead.B) {
      stateReg := sFillLiteral
    }
  }

  when(stateReg === sEmitLiteral && io.out.fire) {
    val nextTokenCount = tokenCountReg + 1.U
    tokenCountReg := nextTokenCount

    when(literalCursorReg < literalEndReg) {
      stateReg := sFillLiteral
    }.elsewhen(emitMatchAfterLiteralReg) {
      stateReg := sEmitMatch
    }.otherwise {
      stateReg := sIdle
      anchorReg := sourceBytesReg
      doneReg.frameId := frameIdReg
      doneReg.tokenCount := nextTokenCount
      doneValidReg := true.B
    }
  }

  when(stateReg === sEmitMatch && io.out.fire) {
    val nextTokenCount = tokenCountReg + 1.U
    val matchEnd = pendingPositionReg + pendingLengthReg
    tokenCountReg := nextTokenCount
    anchorReg := matchEnd

    when(pendingLastReg) {
      when(matchEnd < sourceBytesReg) {
        literalCursorReg := matchEnd
        literalEndReg := sourceBytesReg
        literalPayloadReg := 0.U
        literalCountReg := 0.U
        emitMatchAfterLiteralReg := false.B
        stateReg := sFillLiteral
      }.otherwise {
        stateReg := sIdle
        doneReg.frameId := frameIdReg
        doneReg.tokenCount := nextTokenCount
        doneValidReg := true.B
      }
    }.otherwise {
      stateReg := sAwaitDecision
    }
  }
}

object EmitLzSequenceScheduler extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzSequenceScheduler(64, 8, 4),
    Array("--target-dir", "build/lz_sequence_scheduler")
  )
}
