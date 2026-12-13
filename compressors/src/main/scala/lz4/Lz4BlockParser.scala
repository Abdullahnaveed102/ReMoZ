/*
 * ReMoZ | lz4 | Lz4BlockParser
 *
 * - Input: in (ByteBeat).
 * - Outputs: out (Lz4Sequence), error (StreamStatus).
 */

package modularhwcomp.formats.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Parses and validates one bounded standard LZ4 block.
  *
  * The complete payload is retained before parsing, which makes truncation and
  * terminal-sequence decisions unambiguous. The parser checks length overflow,
  * literal capacity, zero/future offsets, decoded capacity, and byte framing;
  * history replay remains a separate shared module.
  */
class Lz4BlockParser(
    val maxLiteralBytes: Int = 64,
    val maxBlockBytes: Int = 96,
    val maxDecodedBytes: Int = 64
) extends Module {
  require(maxLiteralBytes >= 1)
  require(maxBlockBytes >= 1)
  require(maxDecodedBytes >= 1)

  private val blockCountBits = log2Ceil(maxBlockBytes + 1)
  private val blockIndexBits = math.max(1, log2Ceil(maxBlockBytes))

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new Lz4Sequence(maxLiteralBytes))
    val error = Valid(StreamStatus())
  })

  val sCollect :: sToken :: sLiteralExtension :: sLiterals :: sOffsetLow :: sOffsetHigh :: sMatchExtension :: sEmit :: Nil = Enum(8)
  val stateReg = RegInit(sCollect)

  val payloadMem       = Reg(Vec(maxBlockBytes, UInt(8.W)))
  val collectCountReg  = RegInit(0.U(blockCountBits.W))
  val payloadLengthReg = RegInit(0.U(blockCountBits.W))
  val parseIndexReg    = RegInit(0.U(blockCountBits.W))
  val tokenReg         = RegInit(0.U(8.W))
  val literalLengthReg = RegInit(0.U(32.W))
  val literalIndexReg  =
    RegInit(0.U(log2Ceil(maxLiteralBytes + 1).W))
  val literalDataReg   = RegInit(0.U((maxLiteralBytes * 8).W))
  val offsetLowReg     = RegInit(0.U(8.W))
  val offsetReg        = RegInit(0.U(16.W))
  val matchLengthReg   = RegInit(0.U(32.W))
  val producedReg      = RegInit(0.U(64.W))
  val sequenceCountReg = RegInit(0.U(64.W))
  val outReg           = Reg(new Lz4Sequence(maxLiteralBytes))
  val errorValidReg    = RegInit(false.B)
  val errorBitsReg     = RegInit(StreamStatus.Success)

  val parseAddress = parseIndexReg(blockIndexBits - 1, 0)
  val parseByte = payloadMem(parseAddress)
  val nextParseIndex = parseIndexReg + 1.U
  val atPayloadEnd = parseIndexReg >= payloadLengthReg

  io.in.ready := stateReg === sCollect
  io.out.valid := stateReg === sEmit
  io.out.bits  := outReg
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  errorValidReg := false.B

  when(io.in.fire) {
    val markerInvalid =
      io.in.bits.frameStart =/= (collectCountReg === 0.U)
    val capacityInvalid = collectCountReg >= maxBlockBytes.U
    val invalid = io.in.bits.nBytes =/= 1.U ||
      markerInvalid || capacityInvalid

    when(invalid) {
      stateReg         := sCollect
      collectCountReg  := 0.U
      payloadLengthReg := 0.U
      producedReg      := 0.U
      sequenceCountReg := 0.U
      errorValidReg    := true.B
      errorBitsReg     := Mux(
        capacityInvalid,
        StreamStatus.CapacityExceeded,
        StreamStatus.ProtocolViolation
      )
    }.otherwise {
      payloadMem(collectCountReg(blockIndexBits - 1, 0)) :=
        io.in.bits.data(7, 0)
      collectCountReg := collectCountReg + 1.U
      when(io.in.bits.frameEnd) {
        payloadLengthReg := collectCountReg + 1.U
        parseIndexReg    := 0.U
        producedReg      := 0.U
        sequenceCountReg := 0.U
        stateReg         := sToken
      }
    }
  }

  when(stateReg =/= sCollect && stateReg =/= sEmit && atPayloadEnd) {
    stateReg         := sCollect
    collectCountReg  := 0.U
    payloadLengthReg := 0.U
    producedReg      := 0.U
    sequenceCountReg := 0.U
    errorValidReg    := true.B
    errorBitsReg     := StreamStatus.MalformedStream
  }.otherwise {
    when(stateReg === sToken) {
      val literalNibble = parseByte(7, 4)
      val matchBase = parseByte(3, 0) +& 4.U
      tokenReg         := parseByte
      literalLengthReg := literalNibble
      literalIndexReg  := 0.U
      literalDataReg   := 0.U
      matchLengthReg   := matchBase
      parseIndexReg    := nextParseIndex

      when(literalNibble === 15.U) {
        stateReg := sLiteralExtension
      }.elsewhen(literalNibble =/= 0.U) {
        stateReg := sLiterals
      }.elsewhen(nextParseIndex === payloadLengthReg) {
        outReg.literalData   := 0.U
        outReg.literalLength := 0.U
        outReg.hasMatch      := false.B
        outReg.offset        := 0.U
        outReg.matchLength   := 0.U
        outReg.frameStart    := sequenceCountReg === 0.U
        outReg.frameEnd      := true.B
        sequenceCountReg     := sequenceCountReg + 1.U
        stateReg             := sEmit
      }.otherwise {
        stateReg := sOffsetLow
      }
    }

    when(stateReg === sLiteralExtension) {
      val extended = literalLengthReg +& parseByte
      val overflow = extended(32) ||
        extended(31, 0) > maxLiteralBytes.U
      val unterminated = parseByte === 255.U &&
        nextParseIndex === payloadLengthReg
      parseIndexReg := nextParseIndex

      when(overflow || unterminated) {
        stateReg         := sCollect
        collectCountReg  := 0.U
        payloadLengthReg := 0.U
        producedReg      := 0.U
        sequenceCountReg := 0.U
        errorValidReg    := true.B
        errorBitsReg     := Mux(
          overflow,
          StreamStatus.CapacityExceeded,
          StreamStatus.MalformedStream
        )
      }.otherwise {
        literalLengthReg := extended(31, 0)
        when(parseByte =/= 255.U) {
          literalIndexReg := 0.U
          stateReg        := sLiterals
        }
      }
    }

    when(stateReg === sLiterals) {
      val nextLiteralIndex = literalIndexReg + 1.U
      val completedLiterals = nextLiteralIndex === literalLengthReg
      literalDataReg := literalDataReg |
        (parseByte.asUInt << (literalIndexReg << 3))
      literalIndexReg := nextLiteralIndex
      parseIndexReg   := nextParseIndex

      when(completedLiterals) {
        when(nextParseIndex === payloadLengthReg) {
          val projected = producedReg +& literalLengthReg
          when(projected > maxDecodedBytes.U) {
            stateReg         := sCollect
            collectCountReg  := 0.U
            payloadLengthReg := 0.U
            producedReg      := 0.U
            sequenceCountReg := 0.U
            errorValidReg    := true.B
            errorBitsReg     := StreamStatus.CapacityExceeded
          }.otherwise {
            outReg.literalData := literalDataReg |
              (parseByte.asUInt << (literalIndexReg << 3))
            outReg.literalLength := literalLengthReg
            outReg.hasMatch      := false.B
            outReg.offset        := 0.U
            outReg.matchLength   := 0.U
            outReg.frameStart    := sequenceCountReg === 0.U
            outReg.frameEnd      := true.B
            producedReg          := projected
            sequenceCountReg     := sequenceCountReg + 1.U
            stateReg             := sEmit
          }
        }.otherwise {
          stateReg := sOffsetLow
        }
      }
    }

    when(stateReg === sOffsetLow) {
      offsetLowReg  := parseByte
      parseIndexReg := nextParseIndex
      stateReg      := sOffsetHigh
    }

    when(stateReg === sOffsetHigh) {
      val completedOffset = Cat(parseByte, offsetLowReg)
      val available = producedReg +& literalLengthReg
      val offsetInvalid = completedOffset === 0.U ||
        completedOffset > available
      parseIndexReg := nextParseIndex
      offsetReg     := completedOffset

      when(offsetInvalid) {
        stateReg         := sCollect
        collectCountReg  := 0.U
        payloadLengthReg := 0.U
        producedReg      := 0.U
        sequenceCountReg := 0.U
        errorValidReg    := true.B
        errorBitsReg     := StreamStatus.InvalidOffset
      }.elsewhen(tokenReg(3, 0) === 15.U) {
        stateReg := sMatchExtension
      }.otherwise {
        val projected = available +& matchLengthReg
        when(projected > maxDecodedBytes.U) {
          stateReg         := sCollect
          collectCountReg  := 0.U
          payloadLengthReg := 0.U
          producedReg      := 0.U
          sequenceCountReg := 0.U
          errorValidReg    := true.B
          errorBitsReg     := StreamStatus.CapacityExceeded
        }.otherwise {
          outReg.literalData   := literalDataReg
          outReg.literalLength := literalLengthReg
          outReg.hasMatch      := true.B
          outReg.offset        := completedOffset
          outReg.matchLength   := matchLengthReg
          outReg.frameStart    := sequenceCountReg === 0.U
          outReg.frameEnd      := nextParseIndex === payloadLengthReg
          producedReg          := projected
          sequenceCountReg     := sequenceCountReg + 1.U
          stateReg             := sEmit
        }
      }
    }

    when(stateReg === sMatchExtension) {
      val extended = matchLengthReg +& parseByte
      val overflow = extended(32)
      val unterminated = parseByte === 255.U &&
        nextParseIndex === payloadLengthReg
      parseIndexReg := nextParseIndex

      when(overflow || unterminated) {
        stateReg         := sCollect
        collectCountReg  := 0.U
        payloadLengthReg := 0.U
        producedReg      := 0.U
        sequenceCountReg := 0.U
        errorValidReg    := true.B
        errorBitsReg     := StreamStatus.MalformedStream
      }.otherwise {
        matchLengthReg := extended(31, 0)
        when(parseByte =/= 255.U) {
          val available = producedReg +& literalLengthReg
          val projected = available +& extended(31, 0)
          when(projected > maxDecodedBytes.U) {
            stateReg         := sCollect
            collectCountReg  := 0.U
            payloadLengthReg := 0.U
            producedReg      := 0.U
            sequenceCountReg := 0.U
            errorValidReg    := true.B
            errorBitsReg     := StreamStatus.CapacityExceeded
          }.otherwise {
            outReg.literalData   := literalDataReg
            outReg.literalLength := literalLengthReg
            outReg.hasMatch      := true.B
            outReg.offset        := offsetReg
            outReg.matchLength := extended(31, 0)
            outReg.frameStart  := sequenceCountReg === 0.U
            outReg.frameEnd    := nextParseIndex === payloadLengthReg
            producedReg        := projected
            sequenceCountReg   := sequenceCountReg + 1.U
            stateReg           := sEmit
          }
        }
      }
    }
  }

  when(io.out.fire) {
    when(outReg.frameEnd) {
      stateReg         := sCollect
      collectCountReg  := 0.U
      payloadLengthReg := 0.U
      parseIndexReg    := 0.U
      producedReg      := 0.U
      sequenceCountReg := 0.U
    }.otherwise {
      stateReg := sToken
    }
  }
}

object EmitLz4BlockParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4BlockParser(64, 96, 64),
    Array("--target-dir", "build/lz4_block_parser")
  )
}
