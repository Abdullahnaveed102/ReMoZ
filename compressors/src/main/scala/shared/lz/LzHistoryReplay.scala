/*
 * ReMoZ | shared / lz | LzHistoryReplay
 *
 * - Inputs: cfg (FrameCommand), in (LzToken).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Validating format-neutral inverse for literal and backward-match LZ tokens.
  *
  * One reconstructed byte is committed per output transfer. The circular
  * history write occurs immediately on that transfer, so offsets shorter than a
  * match naturally read newly produced bytes and implement overlapping copies.
  *
  * The selectable block-RAM schedule issues the first match read one cycle
  * early and then prefetches each distinct successor as the current byte
  * commits. Offset-one overlap is forwarded explicitly; a full-window offset is
  * read before its same-address write. Memory collision behavior therefore
  * stays outside the semantic contract while steady replay remains one byte per
  * cycle.
  */
class LzHistoryReplay(
    val maxLiteralBytes: Int = 8,
    val historyBytes: Int = 64,
    val moduleId: Int = 500,
    val useBlockRamHistory: Boolean = false,
    val overlapTokenHandoff: Boolean = false
) extends Module {
  require(maxLiteralBytes >= 1)
  require(historyBytes >= 2 && isPow2(historyBytes))
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val addressBits = log2Ceil(historyBytes)

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new LzToken(maxLiteralBytes)))
    val out    = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
  })

  val historyStore = Module(new LzHistoryByteStore(
    historyBytes, useBlockRam = useBlockRamHistory))
  val readRequestPendingReg = RegInit(false.B)
  val replayByteAvailableReg = RegInit(false.B)
  val forwardedByteReg = Reg(UInt(8.W))
  val forwardedByteValidReg = RegInit(false.B)
  val activeReg = RegInit(false.B)
  val tokenActiveReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val sourceBytesReg = RegInit(0.U(64.W))
  val inputCountKnownReg = RegInit(false.B)
  val expectedTokensReg = RegInit(0.U(64.W))
  val tokenCountReg = RegInit(0.U(64.W))
  val producedReg = RegInit(0.U(64.W))
  val writePointerReg = RegInit(0.U(addressBits.W))
  val tokenReg = Reg(new LzToken(maxLiteralBytes))
  val tokenIndexReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  val tokenIsLiteral = io.in.bits.kind === LzTokenKind.Literal
  val incomingLength = Mux(tokenIsLiteral,
    io.in.bits.literalLength, io.in.bits.matchLength)
  // Only simultaneous output *acceptance* makes that byte valid history.
  // A pending or stalled final byte cannot authorize a new token or offset.
  val committedForInput = if (overlapTokenHandoff)
    Mux(io.out.fire, producedReg + 1.U, producedReg) else producedReg
  val projected = Cat(0.U(1.W), committedForInput) + Cat(0.U(33.W), incomingLength)
  val nextTokenCount = tokenCountReg + 1.U
  val literalPaddingInvalid = (0 until maxLiteralBytes).map { index =>
    index.U >= io.in.bits.literalLength &&
      io.in.bits.literalData(8 * index + 7, 8 * index).orR
  }.reduce(_ || _)
  val literalInvalid = tokenIsLiteral && (
    io.in.bits.literalLength === 0.U ||
    io.in.bits.literalLength > maxLiteralBytes.U ||
    io.in.bits.offset =/= 0.U ||
    io.in.bits.matchLength =/= 0.U ||
    literalPaddingInvalid
  )
  val offsetInvalid = !tokenIsLiteral && (
    io.in.bits.offset === 0.U ||
    io.in.bits.offset > committedForInput ||
    io.in.bits.offset > historyBytes.U
  )
  val matchInvalid = !tokenIsLiteral && (
    io.in.bits.literalLength =/= 0.U ||
    io.in.bits.literalData =/= 0.U ||
    io.in.bits.matchLength === 0.U
  )
  val frameMarkerInvalid = io.in.bits.frameStart =/= (tokenCountReg === 0.U) ||
    (io.in.bits.frameEnd =/= (projected === sourceBytesReg))
  val lengthInvalid = projected(64) || projected(63, 0) > sourceBytesReg
  val tokenCountInvalid = inputCountKnownReg && (
    nextTokenCount > expectedTokensReg ||
    (io.in.bits.frameEnd && nextTokenCount =/= expectedTokensReg) ||
    (!io.in.bits.frameEnd && nextTokenCount === expectedTokensReg)
  )
  val incomingInvalid = literalInvalid || offsetInvalid || matchInvalid ||
    frameMarkerInvalid || lengthInvalid || tokenCountInvalid

  val activeTokenIsLiteral = tokenReg.kind === LzTokenKind.Literal
  val replayAddress = writePointerReg -
    tokenReg.offset(addressBits - 1, 0)
  val nextReplayAddress = writePointerReg + 1.U -
    tokenReg.offset(addressBits - 1, 0)
  val literalByte = (tokenReg.literalData >> (tokenIndexReg << 3))(7, 0)
  val replayByte = Mux(
    forwardedByteValidReg, forwardedByteReg, historyStore.io.readData)
  val outputByte = Mux(activeTokenIsLiteral, literalByte, replayByte)
  val activeTokenLength = Mux(activeTokenIsLiteral,
    tokenReg.literalLength, tokenReg.matchLength)
  val finalTokenByte = tokenIndexReg === activeTokenLength - 1.U
  val matchByteAvailable = replayByteAvailableReg ||
    forwardedByteValidReg || historyStore.io.readValid

  historyStore.io.readEnable := false.B
  historyStore.io.readAddress := replayAddress
  if (useBlockRamHistory) {
    val initialRead = tokenActiveReg && !activeTokenIsLiteral &&
      !readRequestPendingReg && !matchByteAvailable
    val nextUsesCommittedByte = nextReplayAddress === writePointerReg
    val prefetchNext = io.out.fire && !activeTokenIsLiteral &&
      !finalTokenByte && !nextUsesCommittedByte

    historyStore.io.readEnable := initialRead || prefetchNext
    historyStore.io.readAddress :=
      Mux(prefetchNext, nextReplayAddress, replayAddress)

    when(historyStore.io.readEnable) {
      readRequestPendingReg := true.B
    }
    when(historyStore.io.readValid && !historyStore.io.readEnable) {
      readRequestPendingReg := false.B
    }
    when(historyStore.io.readValid && !io.out.fire) {
      replayByteAvailableReg := true.B
    }
  } else {
    historyStore.io.readEnable :=
      tokenActiveReg && !activeTokenIsLiteral
  }

  io.cfg.ready := !activeReg && !tokenActiveReg && !resultValidReg
  val canAdmit = if (overlapTokenHandoff)
    !tokenActiveReg || (io.out.fire && finalTokenByte && !tokenReg.frameEnd) else !tokenActiveReg
  io.in.ready := activeReg && canAdmit && !resultValidReg
  io.out.valid := tokenActiveReg &&
    (activeTokenIsLiteral || !useBlockRamHistory.B || matchByteAvailable)
  io.out.bits.data := outputByte
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := producedReg === 0.U
  io.out.bits.frameEnd := tokenReg.frameEnd && finalTokenByte
  io.result.valid := resultValidReg
  io.result.bits := resultReg

  historyStore.io.writeEnable := io.out.fire
  historyStore.io.writeAddress := writePointerReg
  historyStore.io.writeData := outputByte

  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val zeroCountConsistent = !io.cfg.bits.sourceCountKnown ||
      io.cfg.bits.sourceItemCount =/= 0.U ||
      !io.cfg.bits.inputCountKnown ||
      io.cfg.bits.inputItemCount === 0.U
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.elementBits === 8.U && !io.cfg.bits.signedData &&
      zeroCountConsistent

    frameIdReg := io.cfg.bits.frameId
    sourceBytesReg := io.cfg.bits.sourceItemCount
    inputCountKnownReg := io.cfg.bits.inputCountKnown
    expectedTokensReg := io.cfg.bits.inputItemCount
    tokenCountReg := 0.U
    producedReg := 0.U
    writePointerReg := 0.U
    tokenIndexReg := 0.U
    tokenActiveReg := false.B
    readRequestPendingReg := false.B
    replayByteAvailableReg := false.B
    forwardedByteValidReg := false.B

    when(!supported) {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.elsewhen(io.cfg.bits.sourceItemCount === 0.U) {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.otherwise {
      activeReg := true.B
    }
  }

  when(io.in.fire) {
    readRequestPendingReg := false.B
    replayByteAvailableReg := false.B
    forwardedByteValidReg := false.B
    tokenCountReg := nextTokenCount
    when(incomingInvalid) {
      activeReg := false.B
      tokenActiveReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := Mux(offsetInvalid, StreamStatus.InvalidOffset,
        Mux(lengthInvalid || frameMarkerInvalid || tokenCountInvalid,
          StreamStatus.LengthMismatch, StreamStatus.MalformedStream))
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := nextTokenCount
      resultReg.outputItems(0) := committedForInput
      resultReg.outputBytes(0) := committedForInput
      resultReg.blockCount := nextTokenCount(31, 0)
      resultValidReg := true.B
    }.otherwise {
      tokenReg := io.in.bits
      tokenIndexReg := 0.U
      tokenActiveReg := true.B
    }
  }

  when(io.out.fire) {
    val nextProduced = producedReg + 1.U
    replayByteAvailableReg := false.B
    forwardedByteValidReg := false.B
    when(!activeTokenIsLiteral && !finalTokenByte &&
        nextReplayAddress === writePointerReg) {
      // Offset-one overlap forwards the byte committed on this transfer,
      // avoiding an undefined same-address block-RAM read/write collision.
      forwardedByteReg := outputByte
      forwardedByteValidReg := true.B
    }
    writePointerReg := writePointerReg + 1.U
    producedReg := nextProduced
    when(finalTokenByte) {
      // An accepted valid successor replaces the just-retired token. An
      // invalid successor reports the committed prefix and never emits bytes.
      tokenActiveReg := (if (overlapTokenHandoff) io.in.fire && !incomingInvalid else false.B)
      tokenIndexReg := 0.U
      when(tokenReg.frameEnd) {
        activeReg := false.B
        resultReg.frameId := frameIdReg
        resultReg.status := StreamStatus.Success
        resultReg.sourceId := moduleId.U
        resultReg.inputItems := tokenCountReg
        resultReg.outputItems(0) := nextProduced
        resultReg.outputBytes(0) := nextProduced
        resultReg.blockCount := tokenCountReg(31, 0)
        resultValidReg := true.B
      }
    }.otherwise {
      tokenIndexReg := tokenIndexReg + 1.U
    }
  }
  def this(lanes: Int, bytes: Int, id: Int, ram: Boolean) = this(lanes, bytes, id, ram, false)
}

object EmitLzHistoryReplay extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzHistoryReplay(8, 64),
    Array("--target-dir", "build/lz_history_replay")
  )
}

object EmitLzHistoryReplayBlockRam65536 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzHistoryReplay(
      maxLiteralBytes = 8,
      historyBytes = 65536,
      useBlockRamHistory = true
    ),
    Array("--target-dir", "build/lz_history_replay_bram_65536")
  )
}
