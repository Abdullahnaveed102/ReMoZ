/*
 * ReMoZ | alp | AlpFp32VectorPayloadUnmapper
 *
 * - Inputs: cfg (AlpFp32VectorDescriptor), in (AlpFp32VectorPayloadAtom).
 * - Output: out (AlpFp32SelectedValue).
 */

package modularhwcomp.families.alp

import chisel3._
import chisel3.util.Decoupled

/**
  * Exact logical inverse of [[AlpFp32VectorPayloadMapper]].
  *
  * Decimal FOR deltas are added to the signed base in modulo-2^32 arithmetic;
  * explicit exceptions restore the canonical selected-value zero and retain
  * their raw FP32 pattern. ALP-RD fields restore right parts and dictionary
  * indices, including reconstruction of the width-truncated miss sentinel from
  * the explicit side predicate.
  *
  * One descriptor configures exactly 1,024 canonically framed atoms. No
  * floating-point arithmetic occurs here, and every output is held under
  * backpressure.
  */
class AlpFp32VectorPayloadUnmapper extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32VectorDescriptor))
    val in = Flipped(Decoupled(new AlpFp32VectorPayloadAtom))
    val out = Decoupled(new AlpFp32SelectedValue)
  })

  private val configuredReg = RegInit(false.B)
  private val configReg = Reg(new AlpFp32VectorDescriptor)
  private val positionReg = RegInit(0.U(10.W))
  private val resultReg = Reg(new AlpFp32SelectedValue)
  private val resultValidReg = RegInit(false.B)
  private val clearAfterResultReg = RegInit(false.B)

  private val active = VecInit((0 until 8).map(
    index => index.U < io.cfg.bits.dictionarySize))
  private val unusedZero = VecInit((0 until 8).map { index =>
    active(index) || io.cfg.bits.dictionary(index) === 0.U
  }).asUInt.andR
  private val unique = VecInit((0 until 8).flatMap { left =>
    ((left + 1) until 8).map { right =>
      !active(left) || !active(right) ||
        io.cfg.bits.dictionary(left) =/=
          io.cfg.bits.dictionary(right)
    }
  }).asUInt.andR
  private val fits = VecInit((0 until 8).map { index =>
    !active(index) ||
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
      unusedZero && unique && fits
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
    resultReg.encodedBits := 0.U
    resultReg.rightBits := 0.U
    resultReg.dictionaryIndex := 0.U
    resultReg.needsSide := false.B
    resultReg.sideBits := 0.U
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
  private val primaryCanonical =
    configReg.schemeRd ||
      configReg.bitWidth === 32.U ||
      (io.in.bits.primaryBits >> configReg.bitWidth) === 0.U
  private val rdPrimaryCanonical =
    !configReg.schemeRd ||
      (io.in.bits.primaryBits >> configReg.rightBitWidth) === 0.U
  private val secondaryMask =
    ((1.U(4.W) << configReg.leftBitWidth) - 1.U)(2, 0)
  private val packedMissIndex =
    configReg.dictionarySize(2, 0) & secondaryMask
  private val secondaryCanonical = Mux(
    configReg.schemeRd,
    (io.in.bits.secondaryBits >> configReg.leftBitWidth) === 0.U &&
      Mux(
        io.in.bits.needsSide,
        io.in.bits.secondaryBits === packedMissIndex,
        io.in.bits.secondaryBits < configReg.dictionarySize),
    io.in.bits.secondaryBits === 0.U)
  private val expectedSideWidth = Mux(
    configReg.schemeRd,
    32.U - configReg.rightBitWidth,
    32.U)
  private val sideCanonical = Mux(
    io.in.bits.needsSide,
    io.in.bits.sideWidth === expectedSideWidth &&
      Mux(
        configReg.schemeRd,
        (io.in.bits.sideBits >> expectedSideWidth) === 0.U,
        true.B),
    io.in.bits.sideWidth === 0.U && io.in.bits.sideBits === 0.U)
  private val shapeCanonical =
    io.in.bits.schemeRd === configReg.schemeRd &&
      io.in.bits.primaryWidth === Mux(
        configReg.schemeRd,
        configReg.rightBitWidth,
        configReg.bitWidth) &&
      io.in.bits.secondaryWidth === Mux(
        configReg.schemeRd,
        configReg.leftBitWidth,
        0.U) &&
      io.in.bits.sidePosition === positionReg &&
      primaryCanonical && rdPrimaryCanonical &&
      secondaryCanonical && sideCanonical
  private val atomValid =
    io.in.bits.isValid &&
      io.in.bits.frameStart === first &&
      io.in.bits.frameEnd === last &&
      shapeCanonical

  private val decodedInteger =
    (configReg.baseBits + io.in.bits.primaryBits)(31, 0)

  when(io.in.fire) {
    clearResult()
    when(atomValid) {
      resultReg.schemeRd := configReg.schemeRd
      resultReg.encodedBits := Mux(
        configReg.schemeRd || io.in.bits.needsSide,
        0.U,
        decodedInteger)
      resultReg.rightBits := Mux(
        configReg.schemeRd,
        io.in.bits.primaryBits(30, 0),
        0.U)
      resultReg.dictionaryIndex := Mux(
        configReg.schemeRd,
        Mux(
          io.in.bits.needsSide,
          configReg.dictionarySize(2, 0),
          io.in.bits.secondaryBits),
        0.U)
      resultReg.needsSide := io.in.bits.needsSide
      resultReg.sideBits := Mux(
        io.in.bits.needsSide, io.in.bits.sideBits, 0.U)
      resultReg.frameStart := first
      resultReg.frameEnd := last
      resultReg.isValid := true.B
    }
    clearAfterResultReg := last || !atomValid
    resultValidReg := true.B
    when(!last && atomValid) {
      positionReg := positionReg + 1.U
    }
    when(!atomValid) {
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

/**
  * Direct reciprocal graph for the scheme-independent ALP vector fields.
  *
  * Configuration is accepted atomically by both directions; selected-value
  * records then pass through the mapper and unmapper without a representation
  * shim. This wrapper proves the logical payload boundary independently of the
  * project byte serializer/parser.
  */
class AlpFp32VectorPayloadMapRoundTrip extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32VectorDescriptor))
    val in = Flipped(Decoupled(new AlpFp32SelectedValue))
    val out = Decoupled(new AlpFp32SelectedValue)
  })

  private val mapper = Module(new AlpFp32VectorPayloadMapper)
  private val unmapper = Module(new AlpFp32VectorPayloadUnmapper)

  io.cfg.ready := mapper.io.cfg.ready && unmapper.io.cfg.ready
  mapper.io.cfg.valid := io.cfg.valid && unmapper.io.cfg.ready
  mapper.io.cfg.bits := io.cfg.bits
  unmapper.io.cfg.valid := io.cfg.valid && mapper.io.cfg.ready
  unmapper.io.cfg.bits := io.cfg.bits

  mapper.io.in <> io.in
  unmapper.io.in <> mapper.io.out
  io.out <> unmapper.io.out
}

object EmitAlpFp32VectorPayloadUnmapper extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32VectorPayloadUnmapper,
    Array("--target-dir", "build/alp_fp32_vector_payload_unmapper"))
}


object EmitAlpFp32VectorPayloadMapRoundTrip extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32VectorPayloadMapRoundTrip,
    Array("--target-dir", "build/alp_fp32_vector_payload_map_round_trip"))
}
