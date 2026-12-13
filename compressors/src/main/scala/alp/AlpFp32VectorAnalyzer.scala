/*
 * ReMoZ | alp | AlpFp32VectorAnalyzer
 *
 * - Inputs: cfg (AlpFp32RowGroupSelection), in (AlpFp32SelectedValue).
 * - Output: out (AlpFp32VectorDescriptor).
 */

package modularhwcomp.families.alp

import chisel3._
import chisel3.util.{Decoupled, Enum, PriorityEncoder, Reverse}

/**
  * Per-vector ALP metadata derived from scheme-normalized value records.
  *
  * Decimal vectors expose the first non-exception replacement, signed FOR base,
  * bit width, and exception count. ALP-RD vectors expose only the selected cut,
  * dictionary, and exception count; decimal-only fields are canonical zero.
  */
final class AlpFp32VectorDescriptor extends Bundle {
  val schemeRd = Bool()
  val factor = UInt(4.W)
  val exponent = UInt(4.W)
  val rightBitWidth = UInt(6.W)
  val leftBitWidth = UInt(2.W)
  val dictionarySize = UInt(4.W)
  val dictionary = Vec(8, UInt(16.W))
  val replacementBits = UInt(32.W)
  val baseBits = UInt(32.W)
  val bitWidth = UInt(6.W)
  val exceptionCount = UInt(11.W)
  val sampleCount = UInt(11.W)
  val isValid = Bool()
}

/**
  * Timing-oriented analyzer for one fixed 1,024-value ALP vector.
  *
  * It consumes the output of [[AlpFp32SelectedValueEncoder]]. For decimal ALP,
  * the minimum and maximum of non-exception signed integers are sufficient:
  * replacing every exception by the first non-exception cannot extend that
  * range. An all-exception vector uses upstream's zero replacement/base.
  * ALP-RD needs no FOR analysis and only counts dictionary misses.
  *
  * Range subtraction and dynamic bit-width detection run after the final input
  * has been registered, keeping the per-value path short. Malformed records or
  * framing produce one canonical invalid descriptor and force reconfiguration.
  */
class AlpFp32VectorAnalyzer(val vectorSize: Int = 1024) extends Module {
  require(vectorSize == 1024,
    "the pinned ALP FP32 profile uses exactly 1024 values per vector")

  private val states = Enum(2)
  private val accept = states(0)
  private val finalizeVector = states(1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32RowGroupSelection))
    val in = Flipped(Decoupled(new AlpFp32SelectedValue))
    val out = Decoupled(new AlpFp32VectorDescriptor)
  })

  private val stateReg = RegInit(accept)
  private val configuredReg = RegInit(false.B)
  private val configReg = Reg(new AlpFp32RowGroupSelection)
  private val positionReg = RegInit(0.U(10.W))
  private val exceptionCountReg = RegInit(0.U(11.W))
  private val nonExceptionCountReg = RegInit(0.U(11.W))
  private val replacementReg = Reg(UInt(32.W))
  private val minimumReg = Reg(UInt(32.W))
  private val maximumReg = Reg(UInt(32.W))
  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new AlpFp32VectorDescriptor)

  io.cfg.ready :=
    stateReg === accept && !configuredReg && !resultValidReg
  io.in.ready :=
    stateReg === accept && configuredReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  private def clearResult(): Unit = {
    resultReg.schemeRd := false.B
    resultReg.factor := 0.U
    resultReg.exponent := 0.U
    resultReg.rightBitWidth := 0.U
    resultReg.leftBitWidth := 0.U
    resultReg.dictionarySize := 0.U
    for (index <- 0 until 8) {
      resultReg.dictionary(index) := 0.U
    }
    resultReg.replacementBits := 0.U
    resultReg.baseBits := 0.U
    resultReg.bitWidth := 0.U
    resultReg.exceptionCount := 0.U
    resultReg.sampleCount := 0.U
    resultReg.isValid := false.B
  }

  when(io.cfg.fire) {
    when(AlpFp32SelectionValidation(io.cfg.bits)) {
      configReg := io.cfg.bits
      configuredReg := true.B
      positionReg := 0.U
      exceptionCountReg := 0.U
      nonExceptionCountReg := 0.U
      replacementReg := 0.U
      minimumReg := 0.U
      maximumReg := 0.U
    }.otherwise {
      configuredReg := false.B
      clearResult()
      resultValidReg := true.B
    }
  }

  private val first = positionReg === 0.U
  private val last = positionReg === (vectorSize - 1).U
  private val rightCanonical =
    (io.in.bits.rightBits >> configReg.rightBitWidth) === 0.U
  private val missIndex = configReg.dictionarySize(2, 0)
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
  private val recordValid =
    io.in.bits.isValid &&
      io.in.bits.schemeRd === configReg.schemeRd &&
      io.in.bits.frameStart === first &&
      io.in.bits.frameEnd === last &&
      Mux(configReg.schemeRd, rdCanonical, decimalCanonical)

  when(io.in.fire) {
    when(!recordValid) {
      configuredReg := false.B
      positionReg := 0.U
      clearResult()
      resultValidReg := true.B
    }.otherwise {
      val exception = io.in.bits.needsSide
      exceptionCountReg :=
        exceptionCountReg + exception.asUInt
      when(!configReg.schemeRd && !exception) {
        when(nonExceptionCountReg === 0.U) {
          replacementReg := io.in.bits.encodedBits
          minimumReg := io.in.bits.encodedBits
          maximumReg := io.in.bits.encodedBits
        }.otherwise {
          when(io.in.bits.encodedBits.asSInt < minimumReg.asSInt) {
            minimumReg := io.in.bits.encodedBits
          }
          when(io.in.bits.encodedBits.asSInt > maximumReg.asSInt) {
            maximumReg := io.in.bits.encodedBits
          }
        }
        nonExceptionCountReg := nonExceptionCountReg + 1.U
      }
      when(last) {
        stateReg := finalizeVector
      }.otherwise {
        positionReg := positionReg + 1.U
      }
    }
  }

  when(stateReg === finalizeVector) {
    val range = (maximumReg - minimumReg)(31, 0)
    val width = Mux(
      range === 0.U || nonExceptionCountReg === 0.U,
      0.U(6.W),
      32.U(6.W) - PriorityEncoder(Reverse(range)))
    resultReg.schemeRd := configReg.schemeRd
    resultReg.factor := Mux(configReg.schemeRd, 0.U, configReg.factor)
    resultReg.exponent :=
      Mux(configReg.schemeRd, 0.U, configReg.exponent)
    resultReg.rightBitWidth :=
      Mux(configReg.schemeRd, configReg.rightBitWidth, 0.U)
    resultReg.leftBitWidth :=
      Mux(configReg.schemeRd, configReg.leftBitWidth, 0.U)
    resultReg.dictionarySize :=
      Mux(configReg.schemeRd, configReg.dictionarySize, 0.U)
    for (index <- 0 until 8) {
      resultReg.dictionary(index) :=
        Mux(configReg.schemeRd, configReg.dictionary(index), 0.U)
    }
    resultReg.replacementBits :=
      Mux(configReg.schemeRd || nonExceptionCountReg === 0.U,
        0.U, replacementReg)
    resultReg.baseBits :=
      Mux(configReg.schemeRd || nonExceptionCountReg === 0.U,
        0.U, minimumReg)
    resultReg.bitWidth := Mux(configReg.schemeRd, 0.U, width)
    resultReg.exceptionCount := exceptionCountReg
    resultReg.sampleCount := vectorSize.U
    resultReg.isValid := true.B
    resultValidReg := true.B
    stateReg := accept
  }

  when(io.out.fire) {
    resultValidReg := false.B
    configuredReg := false.B
    positionReg := 0.U
  }
}

object EmitAlpFp32VectorAnalyzer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32VectorAnalyzer,
    Array("--target-dir", "build/alp_fp32_vector_analyzer"))
}
