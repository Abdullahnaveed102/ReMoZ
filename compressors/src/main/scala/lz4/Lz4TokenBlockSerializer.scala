/*
 * ReMoZ | lz4 | Lz4TokenBlockSerializer
 *
 * - Inputs: cfg (FrameCommand), in (LzToken).
 * - Outputs: out (ByteBeat), sequenceStarted (Bool), error (StreamStatus).
 */

package modularhwcomp.formats.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.AddressedByteStore
import modularhwcomp.protocol._

/**
  * Converts format-neutral LZ tokens directly into a raw LZ4 block.
  *
  * LZ4 must know the complete literal-run length before it can emit the run's
  * token and extension bytes. This implementation retains only that pending run
  * in addressed storage, rather than materializing a frame-wide `Lz4Sequence`
  * record. Register storage remains useful for small configurations; the
  * selectable synchronous implementation maps production runs into block RAM.
  *
  * Match search and literal/match decisions remain format-neutral. This module
  * owns only LZ4 validation, literal-run coalescing, and exact byte layout.
  */
class Lz4TokenBlockSerializer(
    val tokenLiteralBytes: Int = 8,
    val maxLiteralRunBytes: Int = 64,
    val useBlockRamLiteralStorage: Boolean = false
) extends Module {
  require(tokenLiteralBytes >= 1)
  require(maxLiteralRunBytes >= tokenLiteralBytes)

  private val literalCountBits = math.max(1, log2Ceil(maxLiteralRunBytes + 1))
  private val addressBits = math.max(1, log2Ceil(maxLiteralRunBytes))
  private val responseDepth = 3
  private val reservedBits = log2Ceil(responseDepth + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new LzToken(tokenLiteralBytes)))
    val out = Decoupled(new ByteBeat(1))
    val sequenceStarted = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val Seq(sIdle, sCollect, sStoreLiteral, sToken, sLiteralExtension,
    sLiterals, sOffsetLow, sOffsetHigh, sMatchExtension) = Enum(9)
  val stateReg = RegInit(sIdle)

  val literalStore = Module(new AddressedByteStore(
    math.max(2, maxLiteralRunBytes), useBlockRamLiteralStorage))
  val literalResponses = Module(new Queue(
    UInt(8.W), responseDepth, pipe = true, flow = false))

  val activeReg = RegInit(false.B)
  // All frame progress is bounded by maxLiteralRunBytes. Keeping these
  // counters capacity-sized avoids a frame-wide 64-bit validation carry chain.
  val sourceBytesReg = RegInit(0.U(literalCountBits.W))
  val inputKnownReg = RegInit(false.B)
  val expectedTokensReg = RegInit(0.U(literalCountBits.W))
  val tokenCountReg = RegInit(0.U(literalCountBits.W))
  val reconstructedReg = RegInit(0.U(literalCountBits.W))
  val sequenceSeenReg = RegInit(false.B)

  val literalLengthReg = RegInit(0.U(literalCountBits.W))
  val literalTokenDataReg = RegInit(0.U((tokenLiteralBytes * 8).W))
  val literalTokenLengthReg =
    RegInit(0.U(log2Ceil(tokenLiteralBytes + 1).W))
  val literalWriteBaseReg = RegInit(0.U(literalCountBits.W))
  val literalWriteIndexReg =
    RegInit(0.U(log2Ceil(tokenLiteralBytes + 1).W))
  val pendingTerminalLiteralReg = RegInit(false.B)

  val sequenceLiteralLengthReg = RegInit(0.U(literalCountBits.W))
  val sequenceHasMatchReg = RegInit(false.B)
  val sequenceOffsetReg = RegInit(0.U(16.W))
  val sequenceMatchLengthReg = RegInit(0.U(32.W))
  val sequenceFrameStartReg = RegInit(false.B)
  val sequenceFrameEndReg = RegInit(false.B)

  val literalReadIssueReg = RegInit(0.U(literalCountBits.W))
  val literalEmittedReg = RegInit(0.U(literalCountBits.W))
  val reservedReg = RegInit(0.U(reservedBits.W))
  val extensionReg = RegInit(0.U(32.W))

  val errorValidReg = RegInit(false.B)
  val errorBitsReg = RegInit(StreamStatus.Success)
  val sequenceStartedReg = RegInit(false.B)

  io.cfg.ready := stateReg === sIdle
  io.in.ready := stateReg === sCollect
  io.error.valid := errorValidReg
  io.error.bits := errorBitsReg
  io.sequenceStarted := sequenceStartedReg

  errorValidReg := false.B
  sequenceStartedReg := false.B

  literalStore.io.writeEnable := stateReg === sStoreLiteral
  literalStore.io.writeAddress :=
    (literalWriteBaseReg + literalWriteIndexReg)(addressBits - 1, 0)
  literalStore.io.writeData :=
    (literalTokenDataReg >> (literalWriteIndexReg << 3))(7, 0)

  val requestLiteralRead = stateReg === sLiterals &&
    literalReadIssueReg < sequenceLiteralLengthReg &&
    reservedReg < responseDepth.U
  literalStore.io.readEnable := requestLiteralRead
  literalStore.io.readAddress := literalReadIssueReg(addressBits - 1, 0)

  literalResponses.io.enq.valid := literalStore.io.readValid
  literalResponses.io.enq.bits := literalStore.io.readData
  assert(!literalStore.io.readValid || literalResponses.io.enq.ready,
    "Lz4TokenBlockSerializer literal response queue overflow")

  val literalOutputFire = stateReg === sLiterals &&
    literalResponses.io.deq.valid && io.out.ready
  literalResponses.io.deq.ready := stateReg === sLiterals && io.out.ready

  when(requestLiteralRead) {
    literalReadIssueReg := literalReadIssueReg + 1.U
  }
  switch(Cat(requestLiteralRead, literalOutputFire)) {
    is("b10".U) { reservedReg := reservedReg + 1.U }
    is("b01".U) { reservedReg := reservedReg - 1.U }
  }
  assert(reservedReg <= responseDepth.U,
    "Lz4TokenBlockSerializer exceeded literal read credits")

  val literalNibble = Mux(
    sequenceLiteralLengthReg < 15.U,
    sequenceLiteralLengthReg,
    15.U
  )
  val matchCode = sequenceMatchLengthReg - 4.U
  val matchNibble = Mux(matchCode < 15.U, matchCode, 15.U)
  val tokenByte = Cat(
    literalNibble(3, 0),
    Mux(sequenceHasMatchReg, matchNibble(3, 0), 0.U(4.W))
  )
  val extensionByte =
    Mux(extensionReg >= 255.U, 255.U, extensionReg(7, 0))

  val ordinaryOutputValid = stateReg === sToken ||
    stateReg === sLiteralExtension ||
    stateReg === sOffsetLow ||
    stateReg === sOffsetHigh ||
    stateReg === sMatchExtension
  io.out.valid := ordinaryOutputValid ||
    (stateReg === sLiterals && literalResponses.io.deq.valid)
  io.out.bits.data := MuxLookup(stateReg, 0.U, Seq(
    sToken -> tokenByte,
    sLiteralExtension -> extensionByte,
    sLiterals -> literalResponses.io.deq.bits,
    sOffsetLow -> sequenceOffsetReg(7, 0),
    sOffsetHigh -> sequenceOffsetReg(15, 8),
    sMatchExtension -> extensionByte
  ))
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := stateReg === sToken && sequenceFrameStartReg

  val finalLiteralByte = stateReg === sLiterals &&
    literalEmittedReg + 1.U === sequenceLiteralLengthReg
  val finalByte = (stateReg === sToken &&
      sequenceLiteralLengthReg === 0.U && !sequenceHasMatchReg) ||
    (finalLiteralByte && !sequenceHasMatchReg) ||
    (stateReg === sOffsetHigh && matchCode < 15.U) ||
    (stateReg === sMatchExtension && extensionReg < 255.U)
  io.out.bits.frameEnd := finalByte && sequenceFrameEndReg

  when(io.cfg.fire) {
    val tokenCountValid = !io.cfg.bits.inputCountKnown ||
      io.cfg.bits.inputItemCount === 0.U
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.sourceItemCount <= maxLiteralRunBytes.U &&
      (!io.cfg.bits.inputCountKnown ||
        io.cfg.bits.inputItemCount <= maxLiteralRunBytes.U) &&
      io.cfg.bits.elementBits === 8.U && !io.cfg.bits.signedData

    sourceBytesReg := io.cfg.bits.sourceItemCount(literalCountBits - 1, 0)
    inputKnownReg := io.cfg.bits.inputCountKnown
    expectedTokensReg :=
      io.cfg.bits.inputItemCount(literalCountBits - 1, 0)
    tokenCountReg := 0.U
    reconstructedReg := 0.U
    sequenceSeenReg := false.B
    literalLengthReg := 0.U
    literalReadIssueReg := 0.U
    literalEmittedReg := 0.U
    reservedReg := 0.U

    when(!supported) {
      activeReg := false.B
      errorValidReg := true.B
      errorBitsReg := StreamStatus.UnsupportedConfig
    }.elsewhen(io.cfg.bits.sourceItemCount === 0.U) {
      when(tokenCountValid) {
        activeReg := true.B
        sequenceLiteralLengthReg := 0.U
        sequenceHasMatchReg := false.B
        sequenceOffsetReg := 0.U
        sequenceMatchLengthReg := 0.U
        sequenceFrameStartReg := true.B
        sequenceFrameEndReg := true.B
        sequenceSeenReg := true.B
        sequenceStartedReg := true.B
        stateReg := sToken
      }.otherwise {
        activeReg := false.B
        errorValidReg := true.B
        errorBitsReg := StreamStatus.LengthMismatch
      }
    }.otherwise {
      activeReg := true.B
      stateReg := sCollect
    }
  }

  when(io.in.fire) {
    val isLiteral = io.in.bits.kind === LzTokenKind.Literal
    val tokenLength = Mux(
      isLiteral, io.in.bits.literalLength, io.in.bits.matchLength)
    val tokenLengthTooWide = tokenLength > maxLiteralRunBytes.U
    val boundedTokenLength = tokenLength(literalCountBits - 1, 0)
    val nextTokenCount = tokenCountReg +& 1.U
    val projected = reconstructedReg +& boundedTokenLength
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
      mergedLiteralLength > maxLiteralRunBytes.U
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
    val lengthInvalid = tokenLengthTooWide ||
      projected > sourceBytesReg ||
      (io.in.bits.frameEnd =/= (projected === sourceBytesReg))
    val countInvalid = inputKnownReg && (
      nextTokenCount > expectedTokensReg ||
      (io.in.bits.frameEnd && nextTokenCount =/= expectedTokensReg) ||
      (!io.in.bits.frameEnd && nextTokenCount === expectedTokensReg)
    )
    val terminalLiteralInvalid = isLiteral && !io.in.bits.frameEnd &&
      projected === sourceBytesReg
    val invalid = literalInvalid || matchInvalid || markersInvalid ||
      lengthInvalid || countInvalid || terminalLiteralInvalid

    when(invalid) {
      activeReg := false.B
      stateReg := sIdle
      literalLengthReg := 0.U
      errorValidReg := true.B
      errorBitsReg := Mux(
        mergedLiteralLength > maxLiteralRunBytes.U,
        StreamStatus.CapacityExceeded,
        Mux(matchInvalid, StreamStatus.MalformedStream,
          Mux(lengthInvalid || countInvalid,
            StreamStatus.LengthMismatch, StreamStatus.ProtocolViolation))
      )
    }.otherwise {
      tokenCountReg := nextTokenCount(literalCountBits - 1, 0)
      reconstructedReg := projected(literalCountBits - 1, 0)

      when(isLiteral) {
        literalTokenDataReg := io.in.bits.literalData
        literalTokenLengthReg := io.in.bits.literalLength
        literalWriteBaseReg := literalLengthReg
        literalWriteIndexReg := 0.U
        literalLengthReg := mergedLiteralLength
        pendingTerminalLiteralReg := io.in.bits.frameEnd
        sequenceHasMatchReg := false.B
        sequenceOffsetReg := 0.U
        sequenceMatchLengthReg := 0.U
        sequenceFrameStartReg := !sequenceSeenReg
        sequenceFrameEndReg := io.in.bits.frameEnd
        stateReg := sStoreLiteral
      }.otherwise {
        sequenceLiteralLengthReg := literalLengthReg
        sequenceHasMatchReg := true.B
        sequenceOffsetReg := io.in.bits.offset(15, 0)
        sequenceMatchLengthReg := io.in.bits.matchLength
        sequenceFrameStartReg := !sequenceSeenReg
        sequenceFrameEndReg := io.in.bits.frameEnd
        sequenceSeenReg := true.B
        sequenceStartedReg := true.B
        stateReg := sToken
      }
    }
  }

  when(stateReg === sStoreLiteral) {
    when(literalWriteIndexReg + 1.U === literalTokenLengthReg) {
      literalWriteIndexReg := 0.U
      when(pendingTerminalLiteralReg) {
        sequenceLiteralLengthReg := literalLengthReg
        sequenceSeenReg := true.B
        sequenceStartedReg := true.B
        stateReg := sToken
      }.otherwise {
        stateReg := sCollect
      }
    }.otherwise {
      literalWriteIndexReg := literalWriteIndexReg + 1.U
    }
  }

  when(io.out.fire) {
    switch(stateReg) {
      is(sToken) {
        when(sequenceLiteralLengthReg >= 15.U) {
          extensionReg := sequenceLiteralLengthReg - 15.U
          stateReg := sLiteralExtension
        }.elsewhen(sequenceLiteralLengthReg =/= 0.U) {
          literalReadIssueReg := 0.U
          literalEmittedReg := 0.U
          reservedReg := 0.U
          stateReg := sLiterals
        }.elsewhen(sequenceHasMatchReg) {
          stateReg := sOffsetLow
        }.otherwise {
          activeReg := false.B
          literalLengthReg := 0.U
          stateReg := sIdle
        }
      }

      is(sLiteralExtension) {
        when(extensionReg >= 255.U) {
          extensionReg := extensionReg - 255.U
        }.otherwise {
          when(sequenceLiteralLengthReg =/= 0.U) {
            literalReadIssueReg := 0.U
            literalEmittedReg := 0.U
            reservedReg := 0.U
            stateReg := sLiterals
          }.elsewhen(sequenceHasMatchReg) {
            stateReg := sOffsetLow
          }.otherwise {
            activeReg := false.B
            literalLengthReg := 0.U
            stateReg := sIdle
          }
        }
      }

      is(sLiterals) {
        literalEmittedReg := literalEmittedReg + 1.U
        when(finalLiteralByte) {
          literalEmittedReg := 0.U
          when(sequenceHasMatchReg) {
            stateReg := sOffsetLow
          }.otherwise {
            activeReg := false.B
            literalLengthReg := 0.U
            stateReg := sIdle
          }
        }
      }

      is(sOffsetLow) {
        stateReg := sOffsetHigh
      }

      is(sOffsetHigh) {
        when(matchCode >= 15.U) {
          extensionReg := matchCode - 15.U
          stateReg := sMatchExtension
        }.otherwise {
          literalLengthReg := 0.U
          when(sequenceFrameEndReg) {
            activeReg := false.B
            stateReg := sIdle
          }.otherwise {
            stateReg := sCollect
          }
        }
      }

      is(sMatchExtension) {
        when(extensionReg >= 255.U) {
          extensionReg := extensionReg - 255.U
        }.otherwise {
          literalLengthReg := 0.U
          when(sequenceFrameEndReg) {
            activeReg := false.B
            stateReg := sIdle
          }.otherwise {
            stateReg := sCollect
          }
        }
      }
    }
  }

  assert(!activeReg || stateReg =/= sIdle,
    "Lz4TokenBlockSerializer active frame cannot be idle")
}

object EmitLz4TokenBlockSerializerRam4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4TokenBlockSerializer(
      tokenLiteralBytes = 8,
      maxLiteralRunBytes = 4096,
      useBlockRamLiteralStorage = true),
    Array("--target-dir", "build/lz4_token_block_serializer_ram_4096")
  )
}
