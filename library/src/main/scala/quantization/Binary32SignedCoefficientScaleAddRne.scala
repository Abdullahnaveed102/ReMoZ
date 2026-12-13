/*
 * ReMoZ | quantization | Binary32SignedCoefficientScaleAddRne
 *
 * - Input: in (Binary32SignedCoefficientScaleAddRequest).
 * - Output: out (Binary32SignedCoefficientScaleAddResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.{Cat, Decoupled}
import modularhwcomp.adapters.{
  Binary32FiniteToBinary64,
  Binary64FiniteToBinary32Rne,
  UnsignedInt64ToBinary64Rne
}

/** One mixed-precision affine reconstruction request. */
final class Binary32SignedCoefficientScaleAddRequest extends Bundle {
  val predictionBits = UInt(32.W)
  val coefficient = SInt(32.W)
  val scaleBits = UInt(64.W)
}

/** One checked nearest-even binary32 reconstruction. */
final class Binary32SignedCoefficientScaleAddResult extends Bundle {
  val reconstructedBits = UInt(32.W)
  val exceptionFlags = UInt(5.W)
  val isValid = Bool()
}

/**
  * Reusable binary32 plus signed-int32 times binary64-scale reconstruction.
  *
  * The operation matches the common C/C++ mixed-precision expression formed by
  * widening prediction and coefficient, multiplying the coefficient by scale
  * in binary64, adding in binary64, and narrowing once to binary32. The signed
  * coefficient and finite binary32 prediction widen exactly; both binary64
  * operations and final narrowing use nearest ties to even. This is the
  * reconstruction arithmetic used by HPEZ's linear quantizer, but no HPEZ index
  * or stream policy appears in the primitive.
  *
  * The request requires a finite prediction and positive finite nonzero scale.
  * Invalid inputs and binary32 overflow return canonical zero with isValid=false.
  * One request is owned at a time and the result is stable under backpressure.
  */
class Binary32SignedCoefficientScaleAddRne extends Module {
  private object State extends ChiselEnum {
    val Idle, LaunchCoefficient, WaitCoefficient, LaunchMultiply, WaitMultiply,
        LaunchPrediction, WaitPrediction, LaunchAdd, WaitAdd, LaunchNarrow,
        WaitNarrow, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new Binary32SignedCoefficientScaleAddRequest))
    val out = Decoupled(new Binary32SignedCoefficientScaleAddResult)
  })

  private val coefficientConvert =
    Module(new UnsignedInt64ToBinary64Rne)
  private val multiply = Module(new Binary64MulRne)
  private val predictionConvert = Module(new Binary32FiniteToBinary64)
  private val add = Module(new Binary64AddSubRneIterative)
  private val narrow = Module(new Binary64FiniteToBinary32Rne)

  private val stateReg = RegInit(Idle)
  private val requestReg =
    Reg(new Binary32SignedCoefficientScaleAddRequest)
  private val coefficient64Reg = Reg(UInt(64.W))
  private val productReg = Reg(UInt(64.W))
  private val prediction64Reg = Reg(UInt(64.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val resultReg =
    Reg(new Binary32SignedCoefficientScaleAddResult)

  coefficientConvert.io.in.valid := false.B
  coefficientConvert.io.in.bits.value := 0.U
  coefficientConvert.io.out.ready := false.B
  multiply.io.in.valid := false.B
  multiply.io.in.bits.lhsBits := 0.U
  multiply.io.in.bits.rhsBits := 0.U
  multiply.io.out.ready := false.B
  predictionConvert.io.in.valid := false.B
  predictionConvert.io.in.bits.storedBits := 0.U
  predictionConvert.io.out.ready := false.B
  add.io.in.valid := false.B
  add.io.in.bits.lhsBits := 0.U
  add.io.in.bits.rhsBits := 0.U
  add.io.in.bits.subtract := false.B
  add.io.out.ready := false.B
  narrow.io.in.valid := false.B
  narrow.io.in.bits.storedBits := 0.U
  narrow.io.out.ready := false.B

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private def finite32(bits: UInt): Bool = bits(30, 23) =/= 255.U
  private def positiveFinite64(bits: UInt): Bool =
    !bits(63) && bits(62, 52) =/= 2047.U && bits(62, 0).orR

  when(io.in.fire) {
    requestReg := io.in.bits
    flagsReg := 0.U
    when(finite32(io.in.bits.predictionBits) &&
        positiveFinite64(io.in.bits.scaleBits)) {
      stateReg := LaunchCoefficient
    }.otherwise {
      resultReg.reconstructedBits := 0.U
      resultReg.exceptionFlags := 0.U
      resultReg.isValid := false.B
      stateReg := Result
    }
  }

  when(stateReg === LaunchCoefficient) {
    val coefficientBits = requestReg.coefficient.asUInt
    val magnitude = Mux(
      coefficientBits(31),
      (~coefficientBits).asUInt +% 1.U(32.W),
      coefficientBits)
    coefficientConvert.io.in.valid := true.B
    coefficientConvert.io.in.bits.value := Cat(0.U(32.W), magnitude)
    when(coefficientConvert.io.in.fire) {
      stateReg := WaitCoefficient
    }
  }

  when(stateReg === WaitCoefficient) {
    coefficientConvert.io.out.ready := true.B
    when(coefficientConvert.io.out.fire) {
      coefficient64Reg := Cat(
        requestReg.coefficient.asUInt(31),
        coefficientConvert.io.out.bits.storedBits(62, 0))
      flagsReg := flagsReg |
        coefficientConvert.io.out.bits.exceptionFlags
      stateReg := LaunchMultiply
    }
  }

  when(stateReg === LaunchMultiply) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := coefficient64Reg
    multiply.io.in.bits.rhsBits := requestReg.scaleBits
    when(multiply.io.in.fire) {
      stateReg := WaitMultiply
    }
  }

  when(stateReg === WaitMultiply) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.fire) {
      productReg := multiply.io.out.bits.storedBits
      flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
      stateReg := LaunchPrediction
    }
  }

  when(stateReg === LaunchPrediction) {
    predictionConvert.io.in.valid := true.B
    predictionConvert.io.in.bits.storedBits := requestReg.predictionBits
    when(predictionConvert.io.in.fire) {
      stateReg := WaitPrediction
    }
  }

  when(stateReg === WaitPrediction) {
    predictionConvert.io.out.ready := true.B
    when(predictionConvert.io.out.fire) {
      prediction64Reg := predictionConvert.io.out.bits.storedBits
      flagsReg := flagsReg |
        predictionConvert.io.out.bits.exceptionFlags
      when(predictionConvert.io.out.bits.isValid) {
        stateReg := LaunchAdd
      }.otherwise {
        resultReg.reconstructedBits := 0.U
        resultReg.exceptionFlags := 0.U
        resultReg.isValid := false.B
        stateReg := Result
      }
    }
  }

  when(stateReg === LaunchAdd) {
    add.io.in.valid := true.B
    add.io.in.bits.lhsBits := prediction64Reg
    add.io.in.bits.rhsBits := productReg
    when(add.io.in.fire) {
      stateReg := WaitAdd
    }
  }

  when(stateReg === WaitAdd) {
    add.io.out.ready := true.B
    when(add.io.out.fire) {
      productReg := add.io.out.bits.storedBits
      flagsReg := flagsReg | add.io.out.bits.exceptionFlags
      stateReg := LaunchNarrow
    }
  }

  when(stateReg === LaunchNarrow) {
    narrow.io.in.valid := true.B
    narrow.io.in.bits.storedBits := productReg
    when(narrow.io.in.fire) {
      stateReg := WaitNarrow
    }
  }

  when(stateReg === WaitNarrow) {
    narrow.io.out.ready := true.B
    when(narrow.io.out.fire) {
      resultReg.reconstructedBits := Mux(
        narrow.io.out.bits.isValid,
        narrow.io.out.bits.storedBits,
        0.U)
      resultReg.exceptionFlags := flagsReg |
        narrow.io.out.bits.exceptionFlags
      resultReg.isValid := narrow.io.out.bits.isValid
      stateReg := Result
    }
  }

  when(io.out.fire) {
    stateReg := Idle
  }
}

object EmitBinary32SignedCoefficientScaleAddRne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32SignedCoefficientScaleAddRne,
    Array("--target-dir",
      "build/binary32_signed_coefficient_scale_add_rne"))
}
