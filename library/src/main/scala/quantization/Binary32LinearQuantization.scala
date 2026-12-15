/*
 * ReMoZ | quantization | Binary32LinearDequantizerRne, Binary32LinearQuantizerRna
 *
 * Quantize a binary32 coefficient using a positive binary32 step.
 * - Round the binary32 quotient to a signed integer, with ties away from zero.
 * - Convert the index back to binary32 before multiplying by the step.
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.{Decoupled, Enum}
import modularhwcomp.adapters.{
  Binary32ToSignedInt64Rna,
  SignedInt64ToBinary32Rne
}

/** One binary32 coefficient and positive binary32 quantum. */
final class Binary32LinearQuantizerRnaRequest extends Bundle {
  val coefficientBits = UInt(32.W)
  val quantumBits = UInt(32.W)
}

/** Signed quantization index plus checked arithmetic status. */
final class Binary32LinearQuantizerRnaResult extends Bundle {
  val indexBits = UInt(64.W)
  val quotientBits = UInt(32.W)
  val isValid = Bool()
  val divisionExceptionFlags = UInt(5.W)
  val indexInexact = Bool()
}

/**
  * Generic binary32 linear quantizer with nearest/ties-away indexing.
  *
  * For a finite coefficient and positive finite quantum, the primitive first
  * computes the correctly rounded binary32 quotient `coefficient / quantum`,
  * then converts that quotient to signed-int64 using nearest/ties-away. That is
  * MGARD's LinearQuantizer rule, published here without hierarchy or codec
  * semantics. One request is internally reserved and the result is stable
  * under arbitrary output stalls.
  */
class Binary32LinearQuantizerRna extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32LinearQuantizerRnaRequest))
    val out = Decoupled(new Binary32LinearQuantizerRnaResult)
  })

  private val idle :: divide :: convert :: output :: Nil = Enum(4)
  private val stateReg = RegInit(idle)
  private val divider = Module(new Binary32DivRne)
  private val converter = Module(new Binary32ToSignedInt64Rna)
  private val resultReg = Reg(new Binary32LinearQuantizerRnaResult)
  private val divisionFlagsReg = RegInit(0.U(5.W))
  private val quotientReg = RegInit(0.U(32.W))

  private val coefficientFinite = io.in.bits.coefficientBits(30, 23) =/= 255.U
  private val quantumFinite = io.in.bits.quantumBits(30, 23) =/= 255.U
  private val quantumPositive = !io.in.bits.quantumBits(31) &&
    io.in.bits.quantumBits(30, 0).orR
  private val inputAccepted = coefficientFinite && quantumFinite &&
    quantumPositive

  io.in.ready := stateReg === idle &&
    Mux(inputAccepted, divider.io.in.ready, true.B)
  io.out.valid := stateReg === output
  io.out.bits := resultReg

  divider.io.in.valid := stateReg === idle && io.in.valid && inputAccepted
  divider.io.in.bits.numeratorBits := io.in.bits.coefficientBits
  divider.io.in.bits.denominatorBits := io.in.bits.quantumBits
  divider.io.out.ready := stateReg === divide && converter.io.in.ready

  converter.io.in.valid := stateReg === divide && divider.io.out.valid
  converter.io.in.bits.storedBits := divider.io.out.bits.storedBits
  converter.io.out.ready := stateReg === convert

  when(stateReg === idle && io.in.fire) {
    when(inputAccepted) {
      stateReg := divide
    }.otherwise {
      resultReg.indexBits := 0.U
      resultReg.quotientBits := 0.U
      resultReg.isValid := false.B
      resultReg.divisionExceptionFlags := 0.U
      resultReg.indexInexact := false.B
      stateReg := output
    }
  }

  when(stateReg === divide && divider.io.out.fire) {
    divisionFlagsReg := divider.io.out.bits.exceptionFlags
    quotientReg := divider.io.out.bits.storedBits
    stateReg := convert
  }

  when(stateReg === convert && converter.io.out.fire) {
    resultReg.indexBits := Mux(
      converter.io.out.bits.isValid, converter.io.out.bits.valueBits, 0.U)
    resultReg.quotientBits := Mux(
      converter.io.out.bits.isValid, quotientReg, 0.U)
    resultReg.isValid := converter.io.out.bits.isValid
    resultReg.divisionExceptionFlags := divisionFlagsReg
    resultReg.indexInexact := converter.io.out.bits.inexact
    stateReg := output
  }

  when(stateReg === output && io.out.fire) {
    stateReg := idle
  }
}

/** One signed-int64 index and positive binary32 quantum. */
final class Binary32LinearDequantizerRneRequest extends Bundle {
  val indexBits = UInt(64.W)
  val quantumBits = UInt(32.W)
}

/** Reconstructed binary32 coefficient plus arithmetic status. */
final class Binary32LinearDequantizerRneResult extends Bundle {
  val coefficientBits = UInt(32.W)
  val isValid = Bool()
  val exceptionFlags = UInt(5.W)
}

/**
  * Generic signed-int64 linear dequantizer to binary32.
  *
  * The integer index is converted to binary32 using nearest/ties-even and then
  * multiplied by the positive finite quantum using separately rounded
  * binary32 arithmetic. This ordering matches MGARD's `quantum * index`
  * expression and keeps both rounding points explicit in the contract. A
  * dedicated registered multiplier request preserves that ordering while
  * preventing integration logic from collapsing the conversion and multiply
  * launch boundaries into one timing path.
  */
class Binary32LinearDequantizerRne(multiplyChoice: Binary32MultiplyChoice) extends Module {
  def this() = this(Binary32MultiplyChoice.Iterative)
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32LinearDequantizerRneRequest))
    val out = Decoupled(new Binary32LinearDequantizerRneResult)
  })

  private val idle :: convert :: launchMultiply :: multiply :: output :: Nil =
    Enum(5)
  private val stateReg = RegInit(idle)
  private val converter = Module(new SignedInt64ToBinary32Rne)
  private val multiplier = Binary32MultiplyChoice.bind(multiplyChoice, "multiplier")
  private val quantumReg = Reg(UInt(32.W))
  private val multiplyRequestReg = Reg(new Binary32MulRneRequest)
  private val conversionFlagsReg = RegInit(0.U(5.W))
  private val resultReg = Reg(new Binary32LinearDequantizerRneResult)

  private val quantumFinite = io.in.bits.quantumBits(30, 23) =/= 255.U
  private val quantumPositive = !io.in.bits.quantumBits(31) &&
    io.in.bits.quantumBits(30, 0).orR
  private val inputAccepted = quantumFinite && quantumPositive

  io.in.ready := stateReg === idle &&
    Mux(inputAccepted, converter.io.in.ready, true.B)
  io.out.valid := stateReg === output
  io.out.bits := resultReg

  converter.io.in.valid := stateReg === idle && io.in.valid && inputAccepted
  converter.io.in.bits.valueBits := io.in.bits.indexBits
  converter.io.out.ready := stateReg === convert

  multiplier.io.in.valid := stateReg === launchMultiply
  multiplier.io.in.bits := multiplyRequestReg
  multiplier.io.out.ready := stateReg === multiply

  when(stateReg === idle && io.in.fire) {
    when(inputAccepted) {
      quantumReg := io.in.bits.quantumBits
      stateReg := convert
    }.otherwise {
      resultReg.coefficientBits := 0.U
      resultReg.isValid := false.B
      resultReg.exceptionFlags := 0.U
      stateReg := output
    }
  }

  when(stateReg === convert && converter.io.out.fire) {
    conversionFlagsReg := converter.io.out.bits.exceptionFlags
    multiplyRequestReg.lhsBits := converter.io.out.bits.storedBits
    multiplyRequestReg.rhsBits := quantumReg
    stateReg := launchMultiply
  }

  when(stateReg === launchMultiply && multiplier.io.in.fire) {
    stateReg := multiply
  }

  when(stateReg === multiply && multiplier.io.out.fire) {
    val flags = conversionFlagsReg | multiplier.io.out.bits.exceptionFlags
    resultReg.coefficientBits := multiplier.io.out.bits.storedBits
    resultReg.isValid := !flags(4, 1).orR
    resultReg.exceptionFlags := flags
    stateReg := output
  }

  when(stateReg === output && io.out.fire) {
    stateReg := idle
  }
}

object EmitBinary32LinearQuantizerRna extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32LinearQuantizerRna,
    Array("--target-dir", "build/binary32_linear_quantizer_rna"))
}

object EmitBinary32LinearDequantizerRne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32LinearDequantizerRne,
    Array("--target-dir", "build/binary32_linear_dequantizer_rne"))
}
