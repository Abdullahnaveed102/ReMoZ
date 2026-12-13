/*
 * ReMoZ | snappy | SnappyRawParser
 *
 * - Input: in (ByteBeat).
 * - Outputs: header (SnappyRawHeader), out (SnappyRecord), done (SnappyRawSummary), error
 *   (StreamStatus).
 */

package modularhwcomp.formats.snappy

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Parses and validates one bounded standard raw Snappy stream.
  *
  * The complete payload is retained before parsing. The parser checks the
  * uncompressed-length varint, literal length forms, copy offsets, decoded
  * capacity, exact source length, and terminal byte position. History replay
  * remains a separate shared module.
  */
class SnappyRawParser(
    val maxLiteralBytes: Int = 64,
    val maxRawBytes: Int = 107,
    val maxDecodedBytes: Int = 64
) extends Module {
  require(maxLiteralBytes >= 1)
  require(maxRawBytes >= 1)
  require(maxDecodedBytes >= 1)

  private val rawCountBits = log2Ceil(maxRawBytes + 1)
  private val rawIndexBits = math.max(1, log2Ceil(maxRawBytes))

  val io = IO(new Bundle {
    val in     = Flipped(Decoupled(new ByteBeat(1)))
    val header = Decoupled(new SnappyRawHeader)
    val out    = Decoupled(new SnappyRecord(maxLiteralBytes))
    val done   = Decoupled(new SnappyRawSummary)
    val error  = Valid(StreamStatus())
  })

  val sCollect :: sVarint :: sHeader :: sTag :: sLiteralLength :: sLiteralData :: sCopyOffset :: sEmit :: sDone :: Nil = Enum(9)
  val stateReg = RegInit(sCollect)

  val rawMem           = Reg(Vec(maxRawBytes, UInt(8.W)))
  val collectCountReg  = RegInit(0.U(rawCountBits.W))
  val rawLengthReg     = RegInit(0.U(rawCountBits.W))
  val parseIndexReg    = RegInit(0.U(rawCountBits.W))
  val varintValueReg   = RegInit(0.U(32.W))
  val varintShiftReg   = RegInit(0.U(6.W))
  val varintCountReg   = RegInit(0.U(3.W))
  val sourceBytesReg   = RegInit(0.U(32.W))
  val producedReg      = RegInit(0.U(32.W))
  val recordCountReg   = RegInit(0.U(32.W))
  val kindReg          = RegInit(SnappyRecordKind.Literal)
  val literalLengthReg = RegInit(0.U(32.W))
  val literalDataReg   = RegInit(0.U((maxLiteralBytes * 8).W))
  val literalIndexReg  =
    RegInit(0.U(log2Ceil(maxLiteralBytes + 1).W))
  val lengthBytesReg   = RegInit(0.U(3.W))
  val lengthIndexReg   = RegInit(0.U(3.W))
  val lengthValueReg   = RegInit(0.U(32.W))
  val copyLengthReg    = RegInit(0.U(7.W))
  val offsetReg        = RegInit(0.U(32.W))
  val offsetBytesReg   = RegInit(0.U(3.W))
  val offsetIndexReg   = RegInit(0.U(3.W))
  val outReg           = Reg(new SnappyRecord(maxLiteralBytes))
  val errorValidReg    = RegInit(false.B)
  val errorBitsReg     = RegInit(StreamStatus.Success)

  val parseAddress = parseIndexReg(rawIndexBits - 1, 0)
  val parseByte = rawMem(parseAddress)
  val nextParseIndex = parseIndexReg + 1.U
  val atRawEnd = parseIndexReg >= rawLengthReg

  io.in.ready     := stateReg === sCollect
  io.header.valid := stateReg === sHeader
  io.header.bits.sourceBytes := sourceBytesReg
  io.out.valid    := stateReg === sEmit
  io.out.bits     := outReg
  io.done.valid   := stateReg === sDone
  io.done.bits.sourceBytes := sourceBytesReg
  io.done.bits.recordCount := recordCountReg
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  errorValidReg := false.B

  def fail(status: StreamStatus.Type): Unit = {
    stateReg         := sCollect
    collectCountReg  := 0.U
    rawLengthReg     := 0.U
    parseIndexReg    := 0.U
    producedReg      := 0.U
    recordCountReg   := 0.U
    errorValidReg    := true.B
    errorBitsReg     := status
  }

  when(io.in.fire) {
    val markerInvalid =
      io.in.bits.frameStart =/= (collectCountReg === 0.U)
    val capacityInvalid = collectCountReg >= maxRawBytes.U
    val invalid = io.in.bits.nBytes =/= 1.U ||
      markerInvalid || capacityInvalid

    when(invalid) {
      fail(Mux(
        capacityInvalid,
        StreamStatus.CapacityExceeded,
        StreamStatus.ProtocolViolation
      ))
    }.otherwise {
      rawMem(collectCountReg(rawIndexBits - 1, 0)) :=
        io.in.bits.data(7, 0)
      collectCountReg := collectCountReg + 1.U
      when(io.in.bits.frameEnd) {
        rawLengthReg   := collectCountReg + 1.U
        parseIndexReg  := 0.U
        varintValueReg := 0.U
        varintShiftReg := 0.U
        varintCountReg := 0.U
        producedReg    := 0.U
        recordCountReg := 0.U
        stateReg       := sVarint
      }
    }
  }

  when(stateReg =/= sCollect && stateReg =/= sHeader &&
      stateReg =/= sEmit && stateReg =/= sDone && atRawEnd) {
    fail(StreamStatus.MalformedStream)
  }.otherwise {
    when(stateReg === sVarint) {
      val payload = parseByte(6, 0)
      val completed = varintValueReg |
        (payload.asUInt << varintShiftReg)
      val fifthOverflow = varintCountReg === 4.U &&
        parseByte(6, 4).orR
      val unterminated = parseByte(7) &&
        (varintCountReg === 4.U || nextParseIndex === rawLengthReg)

      when(fifthOverflow || unterminated) {
        fail(StreamStatus.MalformedStream)
      }.otherwise {
        parseIndexReg := nextParseIndex
        when(parseByte(7)) {
          varintValueReg := completed
          varintShiftReg := varintShiftReg + 7.U
          varintCountReg := varintCountReg + 1.U
        }.otherwise {
          sourceBytesReg := completed
          when(completed > maxDecodedBytes.U) {
            fail(StreamStatus.CapacityExceeded)
          }.elsewhen(completed === 0.U &&
              nextParseIndex =/= rawLengthReg) {
            fail(StreamStatus.LengthMismatch)
          }.otherwise {
            stateReg := sHeader
          }
        }
      }
    }
  }

  when(io.header.fire) {
    when(sourceBytesReg === 0.U) {
      stateReg := sDone
    }.otherwise {
      stateReg := sTag
    }
  }

  when(stateReg === sTag && !atRawEnd) {
    val tagType = parseByte(1, 0)
    val tagCode = parseByte(7, 2)
    parseIndexReg  := nextParseIndex
    literalDataReg := 0.U
    literalIndexReg := 0.U
    lengthValueReg := 0.U
    lengthIndexReg := 0.U
    offsetIndexReg := 0.U

    when(tagType === 0.U) {
      kindReg := SnappyRecordKind.Literal
      when(tagCode < 60.U) {
        val decodedLength = tagCode + 1.U
        literalLengthReg := decodedLength
        when(decodedLength > maxLiteralBytes.U) {
          fail(StreamStatus.CapacityExceeded)
        }.otherwise {
          stateReg := sLiteralData
        }
      }.otherwise {
        lengthBytesReg := tagCode - 59.U
        stateReg       := sLiteralLength
      }
    }.elsewhen(tagType === 1.U) {
      kindReg        := SnappyRecordKind.Copy1
      copyLengthReg  := parseByte(4, 2) +& 4.U
      offsetReg      := parseByte(7, 5) << 8
      offsetBytesReg := 1.U
      stateReg       := sCopyOffset
    }.elsewhen(tagType === 2.U) {
      kindReg        := SnappyRecordKind.Copy2
      copyLengthReg  := tagCode +& 1.U
      offsetReg      := 0.U
      offsetBytesReg := 2.U
      stateReg       := sCopyOffset
    }.otherwise {
      kindReg        := SnappyRecordKind.Copy4
      copyLengthReg  := tagCode +& 1.U
      offsetReg      := 0.U
      offsetBytesReg := 4.U
      stateReg       := sCopyOffset
    }
  }

  when(stateReg === sLiteralLength && !atRawEnd) {
    val completed = lengthValueReg |
      (parseByte.asUInt << (lengthIndexReg << 3))
    parseIndexReg  := nextParseIndex
    lengthValueReg := completed
    when(lengthIndexReg === lengthBytesReg - 1.U) {
      val decodedLength = completed +& 1.U
      when(decodedLength(32) ||
          decodedLength(31, 0) > maxLiteralBytes.U) {
        fail(StreamStatus.CapacityExceeded)
      }.otherwise {
        literalLengthReg := decodedLength(31, 0)
        literalIndexReg  := 0.U
        stateReg         := sLiteralData
      }
    }.otherwise {
      lengthIndexReg := lengthIndexReg + 1.U
    }
  }

  when(stateReg === sLiteralData && !atRawEnd) {
    val completedData = literalDataReg |
      (parseByte.asUInt << (literalIndexReg << 3))
    val nextLiteralIndex = literalIndexReg + 1.U
    val completedLiteral =
      nextLiteralIndex === literalLengthReg
    parseIndexReg    := nextParseIndex
    literalDataReg  := completedData
    literalIndexReg := nextLiteralIndex

    when(completedLiteral) {
      val projected = producedReg +& literalLengthReg
      val exceedsDeclared = projected(32) ||
        projected(31, 0) > sourceBytesReg
      val terminal = projected(31, 0) === sourceBytesReg
      val bytePositionMismatch =
        terminal =/= (nextParseIndex === rawLengthReg)

      when(exceedsDeclared || bytePositionMismatch) {
        fail(StreamStatus.LengthMismatch)
      }.otherwise {
        outReg.kind          := SnappyRecordKind.Literal
        outReg.literalData   := completedData
        outReg.literalLength := literalLengthReg
        outReg.offset        := 0.U
        outReg.copyLength    := 0.U
        outReg.frameStart    := recordCountReg === 0.U
        outReg.frameEnd      := terminal
        producedReg          := projected(31, 0)
        recordCountReg       := recordCountReg + 1.U
        stateReg             := sEmit
      }
    }
  }

  when(stateReg === sCopyOffset && !atRawEnd) {
    val completedOffset = offsetReg |
      (parseByte.asUInt << (offsetIndexReg << 3))
    parseIndexReg := nextParseIndex
    offsetReg     := completedOffset

    when(offsetIndexReg === offsetBytesReg - 1.U) {
      val projected = producedReg +& copyLengthReg
      val offsetInvalid = completedOffset === 0.U ||
        completedOffset > producedReg
      val exceedsDeclared = projected(32) ||
        projected(31, 0) > sourceBytesReg
      val terminal = projected(31, 0) === sourceBytesReg
      val bytePositionMismatch =
        terminal =/= (nextParseIndex === rawLengthReg)

      when(offsetInvalid) {
        fail(StreamStatus.InvalidOffset)
      }.elsewhen(exceedsDeclared || bytePositionMismatch) {
        fail(StreamStatus.LengthMismatch)
      }.otherwise {
        outReg.kind          := kindReg
        outReg.literalData   := 0.U
        outReg.literalLength := 0.U
        outReg.offset        := completedOffset
        outReg.copyLength    := copyLengthReg
        outReg.frameStart    := recordCountReg === 0.U
        outReg.frameEnd      := terminal
        producedReg          := projected(31, 0)
        recordCountReg       := recordCountReg + 1.U
        stateReg             := sEmit
      }
    }.otherwise {
      offsetIndexReg := offsetIndexReg + 1.U
    }
  }

  when(io.out.fire) {
    when(outReg.frameEnd) {
      stateReg := sDone
    }.otherwise {
      stateReg := sTag
    }
  }

  when(io.done.fire) {
    stateReg        := sCollect
    collectCountReg := 0.U
    rawLengthReg    := 0.U
    parseIndexReg   := 0.U
    producedReg     := 0.U
    recordCountReg  := 0.U
  }
}

object EmitSnappyRawParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyRawParser(64, 107, 64),
    Array("--target-dir", "build/snappy_raw_parser")
  )
}
