/*
 * ReMoZ | alp | AlpFp32VectorPayloadMapper
 *
 * - Inputs: cfg (AlpFp32VectorDescriptor), in (AlpFp32SelectedValue).
 * - Output: out (AlpFp32VectorPayloadAtom).
 */

package modularhwcomp.families.alp

import chisel3._
import chisel3.util.Decoupled

/**
  * Serialization-ready fields derived from one retained ALP selected value.
  *
  * Decimal records use primaryBits for the replacement-substituted FOR delta.
  * ALP-RD records use primaryBits for the right part and secondaryBits for the
  * dictionary code. Side records always carry their explicit vector position;
  * sideBits/sideWidth select the raw FP32 exception or the ALP-RD left part.
  */
final class AlpFp32VectorPayloadAtom extends Bundle {
  val schemeRd = Bool()
  val primaryBits = UInt(32.W)
  val primaryWidth = UInt(6.W)
  val secondaryBits = UInt(3.W)
  val secondaryWidth = UInt(2.W)
  val needsSide = Bool()
  val sidePosition = UInt(10.W)
  val sideBits = UInt(32.W)
  val sideWidth = UInt(6.W)
  val frameStart = Bool()
  val frameEnd = Bool()
  val isValid = Bool()
}

/**
  * Converts selected ALP records to the exact logical fields of the ALP1 vector
  * payload without imposing a physical byte layout.
  *
  * Decimal exceptions are replaced before unsigned wraparound subtraction from
  * the signed FOR base; their original FP32 patterns remain on the side stream.
  * ALP-RD records retain independent right-part and dictionary-index fields,
  * while misses retain the exact left part. This separation lets the enclosing
  * serializer reuse the generic LSB reservoir for either field sequence.
  *
  * One descriptor configures exactly 1,024 canonically framed records. Output
  * is held under backpressure, and a malformed record produces one canonical
  * invalid atom before the mapper requires a new descriptor.
  */
class AlpFp32VectorPayloadMapper extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32VectorDescriptor))
    val in = Flipped(Decoupled(new AlpFp32SelectedValue))
    val out = Decoupled(new AlpFp32VectorPayloadAtom)
  })

  private val configuredReg = RegInit(false.B)
  private val configReg = Reg(new AlpFp32VectorDescriptor)
  private val positionReg = RegInit(0.U(10.W))
  private val resultReg = Reg(new AlpFp32VectorPayloadAtom)
  private val resultValidReg = RegInit(false.B)
  private val clearAfterResultReg = RegInit(false.B)

  private val dictionaryActive = VecInit((0 until 8).map(
    index => index.U < io.cfg.bits.dictionarySize))
  private val unusedDictionaryZero = VecInit((0 until 8).map { index =>
    dictionaryActive(index) || io.cfg.bits.dictionary(index) === 0.U
  }).asUInt.andR
  private val dictionaryUnique = VecInit((0 until 8).flatMap { left =>
    ((left + 1) until 8).map { right =>
      !dictionaryActive(left) ||
        !dictionaryActive(right) ||
        io.cfg.bits.dictionary(left) =/=
          io.cfg.bits.dictionary(right)
    }
  }).asUInt.andR
  private val dictionaryFitsCut = VecInit((0 until 8).map { index =>
    !dictionaryActive(index) ||
      (io.cfg.bits.dictionary(index) >>
        (32.U - io.cfg.bits.rightBitWidth)) === 0.U
  }).asUInt.andR
  private val expectedLeftWidth = Mux(
    io.cfg.bits.dictionarySize <= 2.U,
    1.U(2.W),
    Mux(io.cfg.bits.dictionarySize <= 4.U, 2.U(2.W), 3.U(2.W)))
  private val decimalConfigValid =
    !io.cfg.bits.schemeRd &&
      io.cfg.bits.factor <= 9.U &&
      io.cfg.bits.exponent <= 10.U &&
      io.cfg.bits.factor <= io.cfg.bits.exponent &&
      io.cfg.bits.rightBitWidth === 0.U &&
      io.cfg.bits.leftBitWidth === 0.U &&
      io.cfg.bits.dictionarySize === 0.U &&
      io.cfg.bits.dictionary.asUInt === 0.U &&
      io.cfg.bits.bitWidth <= 32.U
  private val rdConfigValid =
    io.cfg.bits.schemeRd &&
      io.cfg.bits.factor === 0.U &&
      io.cfg.bits.exponent === 0.U &&
      io.cfg.bits.rightBitWidth >= 16.U &&
      io.cfg.bits.rightBitWidth <= 31.U &&
      io.cfg.bits.leftBitWidth === expectedLeftWidth &&
      io.cfg.bits.dictionarySize >= 1.U &&
      io.cfg.bits.dictionarySize <= 8.U &&
      io.cfg.bits.replacementBits === 0.U &&
      io.cfg.bits.baseBits === 0.U &&
      io.cfg.bits.bitWidth === 0.U &&
      unusedDictionaryZero &&
      dictionaryUnique && dictionaryFitsCut
  private val configValid =
    io.cfg.bits.isValid &&
      io.cfg.bits.sampleCount === 1024.U &&
      io.cfg.bits.exceptionCount <= 1024.U &&
      Mux(io.cfg.bits.schemeRd, rdConfigValid, decimalConfigValid)

  io.cfg.ready := !configuredReg && !resultValidReg
  io.in.ready := configuredReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  private def clearResult(): Unit = {
    resultReg.schemeRd := false.B
    resultReg.primaryBits := 0.U
    resultReg.primaryWidth := 0.U
    resultReg.secondaryBits := 0.U
    resultReg.secondaryWidth := 0.U
    resultReg.needsSide := false.B
    resultReg.sidePosition := 0.U
    resultReg.sideBits := 0.U
    resultReg.sideWidth := 0.U
    resultReg.frameStart := false.B
    resultReg.frameEnd := false.B
    resultReg.isValid := false.B
  }

  when(io.cfg.fire) {
    when(configValid) {
      configReg := io.cfg.bits
      configuredReg := true.B
      positionReg := 0.U
    }.otherwise {
      configuredReg := false.B
      clearResult()
      clearAfterResultReg := true.B
      resultValidReg := true.B
    }
  }

  private val first = positionReg === 0.U
  private val last = positionReg === 1023.U
  private val missIndex = configReg.dictionarySize(2, 0)
  private val rightCanonical =
    (io.in.bits.rightBits >> configReg.rightBitWidth) === 0.U
  private val decimalCanonical =
    !io.in.bits.schemeRd &&
      io.in.bits.rightBits === 0.U &&
      io.in.bits.dictionaryIndex === 0.U &&
      Mux(
        io.in.bits.needsSide,
        io.in.bits.encodedBits === 0.U,
        io.in.bits.sideBits === 0.U)
  private val rdCanonical =
    io.in.bits.schemeRd &&
      io.in.bits.encodedBits === 0.U &&
      rightCanonical &&
      Mux(
        io.in.bits.needsSide,
        io.in.bits.dictionaryIndex === missIndex &&
          io.in.bits.sideBits(31, 16) === 0.U &&
          (io.in.bits.sideBits(15, 0) >>
            (32.U - configReg.rightBitWidth)) === 0.U,
        io.in.bits.dictionaryIndex < configReg.dictionarySize &&
          io.in.bits.sideBits === 0.U)
  private val normalizedDecimal = Mux(
    io.in.bits.needsSide,
    configReg.replacementBits,
    io.in.bits.encodedBits)
  private val decimalDelta =
    (normalizedDecimal - configReg.baseBits)(31, 0)
  // Upstream writes a dictionary-size miss sentinel into the selected packed
  // width. For power-of-two dictionary sizes this deliberately truncates to
  // zero; the positional exception stream remains the authoritative miss map.
  private val secondaryMask =
    ((1.U(4.W) << configReg.leftBitWidth) - 1.U)(2, 0)
  private val deltaCanonical =
    configReg.bitWidth === 32.U ||
      (decimalDelta >> configReg.bitWidth) === 0.U
  private val recordValid =
    io.in.bits.isValid &&
      io.in.bits.schemeRd === configReg.schemeRd &&
      io.in.bits.frameStart === first &&
      io.in.bits.frameEnd === last &&
      Mux(configReg.schemeRd, rdCanonical,
        decimalCanonical && deltaCanonical)

  when(io.in.fire) {
    clearResult()
    when(recordValid) {
      resultReg.schemeRd := configReg.schemeRd
      resultReg.primaryBits := Mux(
        configReg.schemeRd,
        io.in.bits.rightBits,
        decimalDelta)
      resultReg.primaryWidth := Mux(
        configReg.schemeRd,
        configReg.rightBitWidth,
        configReg.bitWidth)
      resultReg.secondaryBits := Mux(
        configReg.schemeRd,
        io.in.bits.dictionaryIndex & secondaryMask,
        0.U)
      resultReg.secondaryWidth := Mux(
        configReg.schemeRd,
        configReg.leftBitWidth,
        0.U)
      resultReg.needsSide := io.in.bits.needsSide
      resultReg.sidePosition := positionReg
      resultReg.sideBits := Mux(
        io.in.bits.needsSide, io.in.bits.sideBits, 0.U)
      resultReg.sideWidth := Mux(
        io.in.bits.needsSide,
        Mux(configReg.schemeRd,
          32.U - configReg.rightBitWidth,
          32.U),
        0.U)
      resultReg.frameStart := first
      resultReg.frameEnd := last
      resultReg.isValid := true.B
    }
    clearAfterResultReg := last || !recordValid
    resultValidReg := true.B
    when(!last && recordValid) {
      positionReg := positionReg + 1.U
    }
    when(!recordValid) {
      configuredReg := false.B
      positionReg := 0.U
    }
  }

  when(io.out.fire) {
    resultValidReg := false.B
    when(clearAfterResultReg) {
      configuredReg := false.B
      positionReg := 0.U
    }
  }
}

object EmitAlpFp32VectorPayloadMapper extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32VectorPayloadMapper,
    Array("--target-dir", "build/alp_fp32_vector_payload_mapper"))
}

