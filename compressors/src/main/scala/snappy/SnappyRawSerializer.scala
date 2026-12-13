/*
 * ReMoZ | snappy | SnappyRawSerializer
 *
 * - Inputs: cfg (FrameCommand), in (SnappyRecord).
 * - Outputs: out (ByteBeat), error (StreamStatus).
 */

package modularhwcomp.formats.snappy

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes semantic records into a standard raw Snappy stream.
  *
  * A raw stream starts with the uncompressed byte count as a base-128 varint,
  * followed by literal and COPY_1/COPY_2/COPY_4 records. The module preserves
  * the selected physical copy kind so format policy can be changed upstream
  * without changing byte serialization.
  */
class SnappyRawSerializer(val maxLiteralBytes: Int = 64) extends Module {
  require(maxLiteralBytes >= 1)

  private val literalIndexBits = log2Ceil(maxLiteralBytes + 1)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new FrameCommand))
    val in    = Flipped(Decoupled(new SnappyRecord(maxLiteralBytes)))
    val out   = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sVarint :: sRecord :: sTag :: sLiteralLength :: sLiteralData :: sCopyOffset :: Nil = Enum(7)
  val stateReg = RegInit(sIdle)

  val sourceBytesReg      = RegInit(0.U(32.W))
  val varintValueReg      = RegInit(0.U(32.W))
  val varintFirstReg      = RegInit(false.B)
  val recordReg           = Reg(new SnappyRecord(maxLiteralBytes))
  val recordCountReg      = RegInit(0.U(32.W))
  val inputKnownReg       = RegInit(false.B)
  val expectedRecordsReg  = RegInit(0.U(64.W))
  val producedReg         = RegInit(0.U(32.W))
  val literalIndexReg     = RegInit(0.U(literalIndexBits.W))
  val lengthValueReg      = RegInit(0.U(32.W))
  val lengthBytesReg      = RegInit(0.U(3.W))
  val lengthIndexReg      = RegInit(0.U(3.W))
  val offsetBytesReg      = RegInit(0.U(3.W))
  val offsetIndexReg      = RegInit(0.U(3.W))
  val errorValidReg       = RegInit(false.B)
  val errorBitsReg        = RegInit(StreamStatus.Success)

  val literalLengthMinusOne = recordReg.literalLength - 1.U
  val literalLengthByteCount = Mux(
    literalLengthMinusOne <= "hff".U, 1.U,
    Mux(
      literalLengthMinusOne <= "hffff".U, 2.U,
      Mux(literalLengthMinusOne <= "hffffff".U, 3.U, 4.U)
    )
  )
  val literalTag = Mux(
    recordReg.literalLength <= 60.U,
    literalLengthMinusOne << 2,
    (59.U + literalLengthByteCount) << 2
  )
  val copy1Tag = 1.U |
    ((recordReg.copyLength - 4.U) << 2) |
    ((recordReg.offset >> 8) << 5)
  val copy2Tag = 2.U | ((recordReg.copyLength - 1.U) << 2)
  val copy4Tag = 3.U | ((recordReg.copyLength - 1.U) << 2)
  val tagByte = MuxLookup(recordReg.kind.asUInt, 0.U, Seq(
    SnappyRecordKind.Literal.asUInt -> literalTag,
    SnappyRecordKind.Copy1.asUInt   -> copy1Tag,
    SnappyRecordKind.Copy2.asUInt   -> copy2Tag,
    SnappyRecordKind.Copy4.asUInt   -> copy4Tag
  ))(7, 0)

  val varintLast = varintValueReg < 128.U
  val varintByte = Mux(
    varintLast,
    varintValueReg(6, 0),
    Cat(1.U(1.W), varintValueReg(6, 0))
  )
  val literalByte =
    (recordReg.literalData >> (literalIndexReg << 3))(7, 0)
  val lengthByte =
    (lengthValueReg >> (lengthIndexReg << 3))(7, 0)
  val offsetByte =
    (recordReg.offset >> (offsetIndexReg << 3))(7, 0)

  val outputByte = MuxLookup(stateReg, 0.U, Seq(
    sVarint        -> varintByte,
    sTag           -> tagByte,
    sLiteralLength -> lengthByte,
    sLiteralData   -> literalByte,
    sCopyOffset    -> offsetByte
  ))
  val finalLiteralByte = stateReg === sLiteralData &&
    literalIndexReg === recordReg.literalLength - 1.U
  val finalOffsetByte = stateReg === sCopyOffset &&
    offsetIndexReg === offsetBytesReg - 1.U
  val finalByte = (stateReg === sVarint && varintLast &&
      sourceBytesReg === 0.U) ||
    (recordReg.frameEnd && (finalLiteralByte || finalOffsetByte))

  io.cfg.ready := stateReg === sIdle
  io.in.ready  := stateReg === sRecord
  io.out.valid := stateReg === sVarint || stateReg === sTag ||
    stateReg === sLiteralLength || stateReg === sLiteralData ||
    stateReg === sCopyOffset
  io.out.bits.data       := outputByte
  io.out.bits.nBytes     := 1.U
  io.out.bits.frameStart := stateReg === sVarint && varintFirstReg
  io.out.bits.frameEnd   := finalByte
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  errorValidReg := false.B

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.sourceItemCount <= "hffffffff".U &&
      io.cfg.bits.elementBits === 8.U &&
      !io.cfg.bits.signedData
    val zeroCountMismatch = io.cfg.bits.sourceItemCount === 0.U &&
      io.cfg.bits.inputCountKnown && io.cfg.bits.inputItemCount =/= 0.U

    sourceBytesReg := io.cfg.bits.sourceItemCount(31, 0)
    varintValueReg := io.cfg.bits.sourceItemCount(31, 0)
    varintFirstReg := true.B
    recordCountReg := 0.U
    producedReg    := 0.U
    inputKnownReg      := io.cfg.bits.inputCountKnown
    expectedRecordsReg := io.cfg.bits.inputItemCount

    when(!supported) {
      stateReg        := sIdle
      errorValidReg   := true.B
      errorBitsReg    := StreamStatus.UnsupportedConfig
    }.elsewhen(zeroCountMismatch) {
      stateReg        := sIdle
      errorValidReg   := true.B
      errorBitsReg    := StreamStatus.LengthMismatch
    }.otherwise {
      stateReg := sVarint
    }
  }

  when(io.in.fire) {
    val isLiteral = io.in.bits.kind === SnappyRecordKind.Literal
    val isCopy1   = io.in.bits.kind === SnappyRecordKind.Copy1
    val isCopy2   = io.in.bits.kind === SnappyRecordKind.Copy2
    val isCopy4   = io.in.bits.kind === SnappyRecordKind.Copy4
    val nextRecordCount = recordCountReg + 1.U
    val recordLength = Mux(
      isLiteral,
      io.in.bits.literalLength,
      io.in.bits.copyLength
    )
    val projected = producedReg +& recordLength
    val literalPaddingInvalid = (0 until maxLiteralBytes).map { index =>
      index.U >= io.in.bits.literalLength &&
        io.in.bits.literalData(8 * index + 7, 8 * index).orR
    }.reduce(_ || _)
    val literalInvalid = isLiteral && (
      io.in.bits.literalLength === 0.U ||
      io.in.bits.literalLength > maxLiteralBytes.U ||
      io.in.bits.offset =/= 0.U ||
      io.in.bits.copyLength =/= 0.U ||
      literalPaddingInvalid
    )
    val copyCommonInvalid = !isLiteral && (
      io.in.bits.literalData =/= 0.U ||
      io.in.bits.literalLength =/= 0.U ||
      io.in.bits.offset === 0.U ||
      io.in.bits.offset > producedReg ||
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
    val lengthInvalid = projected(32) ||
      projected(31, 0) > sourceBytesReg ||
      (io.in.bits.frameEnd =/= (projected(31, 0) === sourceBytesReg))
    val countInvalid = inputKnownReg && (
      nextRecordCount > expectedRecordsReg ||
      (io.in.bits.frameEnd && nextRecordCount =/= expectedRecordsReg) ||
      (!io.in.bits.frameEnd && nextRecordCount === expectedRecordsReg)
    )
    val invalid = literalInvalid || copyCommonInvalid || copyFormInvalid ||
      markerInvalid || lengthInvalid || countInvalid

    when(invalid) {
      stateReg        := sIdle
      errorValidReg   := true.B
      errorBitsReg    := Mux(
        lengthInvalid || countInvalid,
        StreamStatus.LengthMismatch,
        Mux(markerInvalid, StreamStatus.ProtocolViolation,
          StreamStatus.MalformedStream)
      )
    }.otherwise {
      recordReg      := io.in.bits
      recordCountReg := nextRecordCount
      producedReg    := projected(31, 0)
      stateReg       := sTag
    }
  }

  when(io.out.fire) {
    switch(stateReg) {
      is(sVarint) {
        varintFirstReg := false.B
        when(varintLast) {
          when(sourceBytesReg === 0.U) {
            stateReg := sIdle
          }.otherwise {
            stateReg := sRecord
          }
        }.otherwise {
          varintValueReg := varintValueReg >> 7
        }
      }

      is(sTag) {
        when(recordReg.kind === SnappyRecordKind.Literal) {
          literalIndexReg := 0.U
          when(recordReg.literalLength <= 60.U) {
            stateReg := sLiteralData
          }.otherwise {
            lengthValueReg := literalLengthMinusOne
            lengthBytesReg := literalLengthByteCount
            lengthIndexReg := 0.U
            stateReg       := sLiteralLength
          }
        }.otherwise {
          offsetIndexReg := 0.U
          offsetBytesReg := Mux(
            recordReg.kind === SnappyRecordKind.Copy1,
            1.U,
            Mux(recordReg.kind === SnappyRecordKind.Copy2, 2.U, 4.U)
          )
          stateReg := sCopyOffset
        }
      }

      is(sLiteralLength) {
        when(lengthIndexReg === lengthBytesReg - 1.U) {
          literalIndexReg := 0.U
          stateReg        := sLiteralData
        }.otherwise {
          lengthIndexReg := lengthIndexReg + 1.U
        }
      }

      is(sLiteralData) {
        when(finalLiteralByte) {
          when(recordReg.frameEnd) {
            stateReg := sIdle
          }.otherwise {
            stateReg := sRecord
          }
        }.otherwise {
          literalIndexReg := literalIndexReg + 1.U
        }
      }

      is(sCopyOffset) {
        when(finalOffsetByte) {
          when(recordReg.frameEnd) {
            stateReg := sIdle
          }.otherwise {
            stateReg := sRecord
          }
        }.otherwise {
          offsetIndexReg := offsetIndexReg + 1.U
        }
      }
    }
  }
}

object EmitSnappyRawSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyRawSerializer(64),
    Array("--target-dir", "build/snappy_raw_serializer")
  )
}
