/*
 * ReMoZ | alp | AlpFp32VectorHeader
 *
 * Exact scheme-dependent metadata prefix for one ALP1 vector record.
 * - Definitions: AlpFp32VectorHeaderSerializer, AlpFp32VectorHeaderParseConfig,
 *   AlpFp32VectorHeaderParser.
 */

package modularhwcomp.formats.alp

import chisel3._
import chisel3.util.{Cat, Decoupled, Enum, Valid}
import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/** Exact scheme-dependent metadata prefix for one ALP1 vector record. */
final class AlpFp32VectorHeader extends Bundle {
  val schemeRd = Bool()
  val factor = UInt(4.W)
  val exponent = UInt(4.W)
  val bitWidth = UInt(6.W)
  val baseBits = UInt(32.W)
  val exceptionCount = UInt(11.W)
  val isValid = Bool()
}

/** Shared canonical rules for a project ALP1 vector header. */
private[alp] object AlpFp32VectorHeaderValidation {
  def apply(header: AlpFp32VectorHeader): Bool = {
    val decimal =
      !header.schemeRd &&
        header.factor <= 9.U &&
        header.exponent <= 10.U &&
        header.factor <= header.exponent &&
        header.bitWidth <= 32.U
    val rd =
      header.schemeRd &&
        header.factor === 0.U &&
        header.exponent === 0.U &&
        header.bitWidth === 0.U &&
        header.baseBits === 0.U
    header.isValid &&
      header.exceptionCount <= 1024.U &&
      Mux(header.schemeRd, rd, decimal)
  }
}

/**
  * Serializes the project ALP1 vector prefix byte exactly.
  *
  * Decimal vectors emit factor, exponent, fixed width, one reserved zero byte,
  * signed FOR base bits, and a little-endian exception count (10 bytes total).
  * ALP-RD vectors emit only the two-byte exception count because their cut and
  * dictionary are already frame scoped.
  */
class AlpFp32VectorHeaderSerializer extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new AlpFp32VectorHeader))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  private val activeReg = RegInit(false.B)
  private val headerReg = Reg(new AlpFp32VectorHeader)
  private val byteIndexReg = RegInit(0.U(4.W))
  private val errorValidReg = RegInit(false.B)

  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  io.in.ready := !activeReg
  io.out.valid := activeReg

  private val bytes = Wire(Vec(10, UInt(8.W)))
  bytes := VecInit(Seq.fill(10)(0.U(8.W)))
  bytes(0) := Mux(
    headerReg.schemeRd,
    headerReg.exceptionCount(7, 0),
    headerReg.factor)
  bytes(1) := Mux(
    headerReg.schemeRd,
    headerReg.exceptionCount(10, 8),
    headerReg.exponent)
  bytes(2) := headerReg.bitWidth
  for (index <- 0 until 4) {
    bytes(4 + index) := headerReg.baseBits(8 * index + 7, 8 * index)
  }
  bytes(8) := headerReg.exceptionCount(7, 0)
  bytes(9) := headerReg.exceptionCount(10, 8)

  private val finalIndex = Mux(headerReg.schemeRd, 1.U, 9.U)
  io.out.bits.data := bytes(byteIndexReg)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := byteIndexReg === 0.U
  io.out.bits.frameEnd := byteIndexReg === finalIndex

  when(io.in.fire) {
    when(AlpFp32VectorHeaderValidation(io.in.bits)) {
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

/** Frame-derived scheme command for one bounded vector-header parse. */
final class AlpFp32VectorHeaderParseConfig extends Bundle {
  val schemeRd = Bool()
  val isValid = Bool()
}

/**
  * Parses one reciprocal ALP1 vector prefix under a frame-selected scheme.
  *
  * Configuration and bytes are independent Decoupled transactions. Exact
  * length, markers, reserved byte, narrow-field padding, factor/exponent
  * relationship, width, and exception count are validated before publication.
  */
class AlpFp32VectorHeaderParser extends Module {
  private val states = Enum(3)
  private val collect = states(0)
  private val validate = states(1)
  private val publish = states(2)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32VectorHeaderParseConfig))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new AlpFp32VectorHeader)
    val error = Valid(StreamStatus())
  })

  private val stateReg = RegInit(collect)
  private val configuredReg = RegInit(false.B)
  private val schemeRdReg = RegInit(false.B)
  private val bytesReg = RegInit(VecInit(Seq.fill(10)(0.U(8.W))))
  private val byteIndexReg = RegInit(0.U(4.W))
  private val resultReg = Reg(new AlpFp32VectorHeader)
  private val errorValidReg = RegInit(false.B)

  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  io.cfg.ready := stateReg === collect && !configuredReg
  io.in.ready := stateReg === collect && configuredReg
  io.out.valid := stateReg === publish
  io.out.bits := resultReg

  private def clearResult(): Unit = {
    resultReg.schemeRd := false.B
    resultReg.factor := 0.U
    resultReg.exponent := 0.U
    resultReg.bitWidth := 0.U
    resultReg.baseBits := 0.U
    resultReg.exceptionCount := 0.U
    resultReg.isValid := false.B
  }

  when(io.cfg.fire) {
    when(io.cfg.bits.isValid) {
      schemeRdReg := io.cfg.bits.schemeRd
      configuredReg := true.B
      byteIndexReg := 0.U
    }.otherwise {
      clearResult()
      errorValidReg := true.B
      stateReg := publish
    }
  }

  private val finalIndex = Mux(schemeRdReg, 1.U, 9.U)
  private val inputValid =
    io.in.bits.nBytes === 1.U &&
      io.in.bits.frameStart === (byteIndexReg === 0.U) &&
      io.in.bits.frameEnd === (byteIndexReg === finalIndex)

  when(io.in.fire) {
    when(inputValid) {
      bytesReg(byteIndexReg) := io.in.bits.data(7, 0)
      when(byteIndexReg === finalIndex) {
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

  private val decoded = Wire(new AlpFp32VectorHeader)
  decoded.schemeRd := schemeRdReg
  decoded.factor := Mux(schemeRdReg, 0.U, bytesReg(0)(3, 0))
  decoded.exponent := Mux(schemeRdReg, 0.U, bytesReg(1)(3, 0))
  decoded.bitWidth := Mux(schemeRdReg, 0.U, bytesReg(2)(5, 0))
  decoded.baseBits := Mux(
    schemeRdReg,
    0.U,
    Cat(bytesReg(7), bytesReg(6), bytesReg(5), bytesReg(4)))
  decoded.exceptionCount := Mux(
    schemeRdReg,
    Cat(bytesReg(1)(2, 0), bytesReg(0)),
    Cat(bytesReg(9)(2, 0), bytesReg(8)))
  decoded.isValid := true.B

  private val decimalBytesValid =
    bytesReg(0)(7, 4) === 0.U &&
      bytesReg(1)(7, 4) === 0.U &&
      bytesReg(2)(7, 6) === 0.U &&
      bytesReg(3) === 0.U &&
      bytesReg(9)(7, 3) === 0.U
  private val rdBytesValid = bytesReg(1)(7, 3) === 0.U
  private val decodedValid =
    Mux(schemeRdReg, rdBytesValid, decimalBytesValid) &&
      AlpFp32VectorHeaderValidation(decoded)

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
    configuredReg := false.B
    schemeRdReg := false.B
    byteIndexReg := 0.U
    bytesReg := VecInit(Seq.fill(10)(0.U(8.W)))
  }
}

object EmitAlpFp32VectorHeaderSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32VectorHeaderSerializer,
    Array("--target-dir", "build/alp_fp32_vector_header_serializer"))
}

object EmitAlpFp32VectorHeaderParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32VectorHeaderParser,
    Array("--target-dir", "build/alp_fp32_vector_header_parser"))
}

