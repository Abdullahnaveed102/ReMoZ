/*
 * ReMoZ | alp | AlpFp32FrameHeader
 *
 * Canonical project-owned ALP1 row-group frame header.
 * - Definitions: AlpFp32FrameHeaderSerializer, AlpFp32FrameHeaderParser,
 *   EmitAlpFp32FrameHeaderSerializer.
 */

package modularhwcomp.formats.alp

import chisel3._
import chisel3.util.{Cat, Decoupled, Enum, Valid}
import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/** Canonical project-owned ALP1 row-group frame header. */
final class AlpFp32FrameHeader extends Bundle {
  val schemeRd = Bool()
  val sampleCount = UInt(17.W)
  val vectorCount = UInt(7.W)
  val rightBitWidth = UInt(6.W)
  val leftBitWidth = UInt(2.W)
  val dictionarySize = UInt(4.W)
  val dictionary = Vec(8, UInt(16.W))
  val isValid = Bool()
}

/** Structural rules shared by the reciprocal ALP1 frame-header boundaries. */
private[alp] object AlpFp32FrameHeaderValidation {
  def apply(header: AlpFp32FrameHeader): Bool = {
    val active = VecInit((0 until 8).map(
      index => index.U < header.dictionarySize))
    val unusedZero = VecInit((0 until 8).map { index =>
      active(index) || header.dictionary(index) === 0.U
    }).asUInt.andR
    val unique = VecInit((0 until 8).flatMap { left =>
      ((left + 1) until 8).map { right =>
        !active(left) || !active(right) ||
          header.dictionary(left) =/= header.dictionary(right)
      }
    }).asUInt.andR
    val fits = VecInit((0 until 8).map { index =>
      !active(index) ||
        (header.dictionary(index) >>
          (32.U - header.rightBitWidth)) === 0.U
    }).asUInt.andR
    val expectedLeftWidth = Mux(
      header.dictionarySize <= 2.U,
      1.U(2.W),
      Mux(header.dictionarySize <= 4.U, 2.U(2.W), 3.U(2.W)))
    val extent =
      header.sampleCount =/= 0.U &&
        header.sampleCount <= 102400.U &&
        header.sampleCount(9, 0) === 0.U &&
        header.vectorCount === (header.sampleCount >> 10)
    val decimal =
      !header.schemeRd &&
        header.rightBitWidth === 0.U &&
        header.leftBitWidth === 0.U &&
        header.dictionarySize === 0.U &&
        header.dictionary.asUInt === 0.U
    val rd =
      header.schemeRd &&
        header.rightBitWidth >= 16.U &&
        header.rightBitWidth <= 31.U &&
        header.dictionarySize >= 1.U &&
        header.dictionarySize <= 8.U &&
        header.leftBitWidth === expectedLeftWidth &&
        unusedZero && unique && fits
    header.isValid && extent && Mux(header.schemeRd, rd, decimal)
  }
}

/**
  * Serializes the exact project ALP1 frame prefix.
  *
  * Both schemes emit the common 16-byte little-endian prefix. ALP-RD appends
  * its 20-byte cut/dictionary extension; decimal ALP has no row-group payload
  * because factor and exponent remain vector-local. The emitted ByteBeat frame
  * is precisely one header, allowing a parent to concatenate it with vectors.
  */
class AlpFp32FrameHeaderSerializer extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new AlpFp32FrameHeader))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  private val activeReg = RegInit(false.B)
  private val headerReg = Reg(new AlpFp32FrameHeader)
  private val byteIndexReg = RegInit(0.U(6.W))
  private val errorValidReg = RegInit(false.B)

  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  io.in.ready := !activeReg
  io.out.valid := activeReg

  private val bytes = Wire(Vec(36, UInt(8.W)))
  bytes := VecInit(Seq.fill(36)(0.U(8.W)))
  bytes(0) := "h41".U
  bytes(1) := "h4c".U
  bytes(2) := "h50".U
  bytes(3) := "h31".U
  bytes(4) := 1.U
  bytes(5) := headerReg.schemeRd
  val sampleCount32 = headerReg.sampleCount.pad(32)
  val vectorCount32 = headerReg.vectorCount.pad(32)
  for (index <- 0 until 4) {
    bytes(8 + index) := sampleCount32(8 * index + 7, 8 * index)
    bytes(12 + index) := vectorCount32(8 * index + 7, 8 * index)
  }
  bytes(16) := headerReg.rightBitWidth
  bytes(17) := headerReg.leftBitWidth
  bytes(18) := headerReg.dictionarySize
  for (index <- 0 until 8) {
    bytes(20 + 2 * index) := headerReg.dictionary(index)(7, 0)
    bytes(21 + 2 * index) := headerReg.dictionary(index)(15, 8)
  }

  private val finalIndex = Mux(headerReg.schemeRd, 35.U, 15.U)
  io.out.bits.data := bytes(byteIndexReg)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := byteIndexReg === 0.U
  io.out.bits.frameEnd := byteIndexReg === finalIndex

  when(io.in.fire) {
    when(AlpFp32FrameHeaderValidation(io.in.bits)) {
      headerReg := io.in.bits
      byteIndexReg := 0.U
      activeReg := true.B
    }.otherwise {
      errorValidReg := true.B
    }
  }

  when(io.out.fire) {
    when(byteIndexReg === finalIndex) {
      activeReg := false.B
      byteIndexReg := 0.U
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/**
  * Parses and validates the exact reciprocal ALP1 frame prefix.
  *
  * Bytes are retained only until the bounded 16- or 36-byte header completes.
  * Reserved fields, extent relationships, marker placement, dictionary
  * uniqueness, inactive slots, and cut widths are all checked before one stable
  * header result is published. A malformed header publishes a canonical invalid
  * result and returns to the first-byte boundary after that result transfers.
  */
class AlpFp32FrameHeaderParser extends Module {
  private val states = Enum(3)
  private val collect = states(0)
  private val validate = states(1)
  private val publish = states(2)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new AlpFp32FrameHeader)
    val error = Valid(StreamStatus())
  })

  private val stateReg = RegInit(collect)
  private val bytesReg = RegInit(VecInit(Seq.fill(36)(0.U(8.W))))
  private val byteIndexReg = RegInit(0.U(6.W))
  private val schemeRdReg = RegInit(false.B)
  private val resultReg = Reg(new AlpFp32FrameHeader)
  private val errorValidReg = RegInit(false.B)

  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  io.in.ready := stateReg === collect
  io.out.valid := stateReg === publish
  io.out.bits := resultReg

  private val expectedFinal = Mux(schemeRdReg, 35.U, 15.U)
  private val inputByte = io.in.bits.data(7, 0)
  private val structuralValid =
    io.in.bits.nBytes === 1.U &&
      io.in.bits.frameStart === (byteIndexReg === 0.U) &&
      io.in.bits.frameEnd === (byteIndexReg === expectedFinal)
  private val schemeByteValid =
    byteIndexReg =/= 5.U || inputByte <= 1.U

  private def clearResult(): Unit = {
    resultReg.schemeRd := false.B
    resultReg.sampleCount := 0.U
    resultReg.vectorCount := 0.U
    resultReg.rightBitWidth := 0.U
    resultReg.leftBitWidth := 0.U
    resultReg.dictionarySize := 0.U
    for (index <- 0 until 8) {
      resultReg.dictionary(index) := 0.U
    }
    resultReg.isValid := false.B
  }

  when(io.in.fire) {
    when(structuralValid && schemeByteValid) {
      bytesReg(byteIndexReg) := inputByte
      when(byteIndexReg === 5.U) {
        schemeRdReg := inputByte(0)
      }
      when(byteIndexReg === expectedFinal) {
        stateReg := validate
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
      }
    }.otherwise {
      clearResult()
      errorValidReg := true.B
      stateReg := publish
    }
  }

  private val decoded = Wire(new AlpFp32FrameHeader)
  decoded.schemeRd := bytesReg(5)(0)
  private val sampleCount32 =
    Cat(bytesReg(11), bytesReg(10), bytesReg(9), bytesReg(8))
  private val vectorCount32 =
    Cat(bytesReg(15), bytesReg(14), bytesReg(13), bytesReg(12))
  decoded.sampleCount := sampleCount32(16, 0)
  decoded.vectorCount := vectorCount32(6, 0)
  decoded.rightBitWidth := Mux(decoded.schemeRd, bytesReg(16), 0.U)
  decoded.leftBitWidth := Mux(decoded.schemeRd, bytesReg(17), 0.U)
  decoded.dictionarySize := Mux(decoded.schemeRd, bytesReg(18), 0.U)
  for (index <- 0 until 8) {
    decoded.dictionary(index) := Mux(
      decoded.schemeRd,
      Cat(bytesReg(21 + 2 * index), bytesReg(20 + 2 * index)),
      0.U)
  }
  decoded.isValid := true.B

  private val fixedBytesValid =
    bytesReg(0) === "h41".U &&
      bytesReg(1) === "h4c".U &&
      bytesReg(2) === "h50".U &&
      bytesReg(3) === "h31".U &&
      bytesReg(4) === 1.U &&
      bytesReg(5) <= 1.U &&
      bytesReg(6) === 0.U &&
      bytesReg(7) === 0.U &&
      sampleCount32 <= 102400.U &&
      vectorCount32 <= 100.U
  private val rdReservedValid =
    !decoded.schemeRd || (
      bytesReg(16)(7, 6) === 0.U &&
        bytesReg(17)(7, 2) === 0.U &&
        bytesReg(18)(7, 4) === 0.U &&
        bytesReg(19) === 0.U)
  private val decodedValid =
    fixedBytesValid && rdReservedValid &&
      AlpFp32FrameHeaderValidation(decoded)

  when(stateReg === validate) {
    clearResult()
    when(decodedValid) {
      resultReg := decoded
    }.otherwise {
      errorValidReg := true.B
    }
    stateReg := publish
  }

  when(io.out.fire) {
    stateReg := collect
    byteIndexReg := 0.U
    schemeRdReg := false.B
    bytesReg := VecInit(Seq.fill(36)(0.U(8.W)))
  }
}

object EmitAlpFp32FrameHeaderSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32FrameHeaderSerializer,
    Array("--target-dir", "build/alp_fp32_frame_header_serializer"))
}

object EmitAlpFp32FrameHeaderParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32FrameHeaderParser,
    Array("--target-dir", "build/alp_fp32_frame_header_parser"))
}

