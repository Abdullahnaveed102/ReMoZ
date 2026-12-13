/*
 * ReMoZ | alp | AlpFp32DecimalArithmetic
 *
 * Architecture selector for the common exact binary32 multiply contract.
 * - Definitions: AlpFp32DecimalConstants, AlpFp32DecimalReconstructRequest,
 *   AlpFp32DecimalReconstructResult.
 */

package modularhwcomp.families.alp

import chisel3._
import chisel3.util.{Cat, Decoupled, Enum}
import modularhwcomp.adapters.{
  Binary32FiniteToBinary64,
  Binary64ToSignedInt32TowardZero,
  SignedInt32ToBinary32Request,
  SignedInt32ToBinary32Rne
}
import modularhwcomp.quantization.{
  Binary32AddSubRne,
  Binary32AddSubRneRequest,
  Binary32AddSubRneResult,
  Binary32AddSubRneIterative,
  Binary32MulRne,
  Binary32MulRneRequest,
  Binary32MulRneResult,
  Binary32MulRneIterative
}

/**
  * Architecture selector for the common exact binary32 multiply contract.
  *
  * Both children implement identical ready/valid and IEEE-754 semantics.  The
  * iterative implementation minimizes DSP use; the elastic implementation
  * trades area for latency and initiation rate.  Keeping this choice behind a
  * single contract lets complete ALP consumers measure a genuine compatible
  * substitution instead of maintaining two codec algorithms.
  */
private[alp] class AlpFp32MultiplyService(
    val usePipelinedArithmetic: Boolean) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32MulRneRequest))
    val out = Decoupled(new Binary32MulRneResult)
  })

  if (usePipelinedArithmetic) {
    val implementation = Module(new Binary32MulRne)
    implementation.io.in <> io.in
    io.out <> implementation.io.out
  } else {
    val implementation = Module(new Binary32MulRneIterative)
    implementation.io.in <> io.in
    io.out <> implementation.io.out
  }
}

/** Exact binary32 add/subtract architecture selector paired with the multiplier. */
private[alp] class AlpFp32AddSubtractService(
    val usePipelinedArithmetic: Boolean) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32AddSubRneRequest))
    val out = Decoupled(new Binary32AddSubRneResult)
  })

  if (usePipelinedArithmetic) {
    val implementation = Module(new Binary32AddSubRne)
    implementation.io.in <> io.in
    io.out <> implementation.io.out
  } else {
    val implementation = Module(new Binary32AddSubRneIterative)
    implementation.io.in <> io.in
    io.out <> implementation.io.out
  }
}

/** Exact stored constants from the pinned upstream ALP FP32 tables. */
object AlpFp32DecimalConstants {
  val exponentBits: Vector[BigInt] = Vector(
    "3f800000", "41200000", "42c80000", "447a0000",
    "461c4000", "47c35000", "49742400", "4b189680",
    "4cbebc20", "4e6e6b28", "501502f9"
  ).map(BigInt(_, 16))
  val fractionBits: Vector[BigInt] = Vector(
    "3f800000", "3dcccccd", "3c23d70a", "3a83126f",
    "38d1b717", "3727c5ac", "358637bd", "33d6bf95",
    "322bcc77", "3089705f", "2edbe6ff"
  ).map(BigInt(_, 16))
  val factorBits: Vector[BigInt] = exponentBits.take(10)
  val magicBits: BigInt = BigInt("4b400000", 16)
}

/** One ALP FP32 scaled-integer reconstruction request. */
final class AlpFp32DecimalReconstructRequest extends Bundle {
  val encodedBits = UInt(32.W)
  val factor = UInt(4.W)
  val exponent = UInt(4.W)
  val isValid = Bool()
}

/** Checked reconstructed binary32 value for an ALP integer. */
final class AlpFp32DecimalReconstructResult extends Bundle {
  val storedBits = UInt(32.W)
  val factor = UInt(4.W)
  val exponent = UInt(4.W)
  val isValid = Bool()
}

/**
  * ALP FP32 decimal reconstruction using reusable numeric services.
  *
  * The exact upstream expression is evaluated in binary32 order:
  * signedInt32ToBinary32(encoded) times 10^factor times 10^-exponent.
  * Factor 0..9, exponent 0..10, and factor <= exponent define the frozen
  * project profile. One request is owned at a time; the bounded iterative
  * multiplier keeps the critical path short and the result remains stable
  * under arbitrary backpressure.
  */
class AlpFp32DecimalReconstructor(
    val usePipelinedArithmetic: Boolean = false) extends Module {
  private val states = Enum(8)
  private val idle = states(0)
  private val sendConvert = states(1)
  private val waitConvert = states(2)
  private val sendFactor = states(3)
  private val waitFactor = states(4)
  private val sendFraction = states(5)
  private val waitFraction = states(6)
  private val result = states(7)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new AlpFp32DecimalReconstructRequest))
    val out = Decoupled(new AlpFp32DecimalReconstructResult)
  })

  private val convert = Module(new SignedInt32ToBinary32Rne)
  private val multiply =
    Module(new AlpFp32MultiplyService(usePipelinedArithmetic))
  private val fractionTable =
    VecInit(AlpFp32DecimalConstants.fractionBits.map(_.U(32.W)))
  private val factorTable =
    VecInit(AlpFp32DecimalConstants.factorBits.map(_.U(32.W)))

  private val stateReg = RegInit(idle)
  private val encodedReg = Reg(UInt(32.W))
  private val factorReg = Reg(UInt(4.W))
  private val exponentReg = Reg(UInt(4.W))
  private val valueReg = Reg(UInt(32.W))
  private val resultReg = Reg(new AlpFp32DecimalReconstructResult)

  io.in.ready := stateReg === idle
  io.out.valid := stateReg === result
  io.out.bits := resultReg

  convert.io.in.valid := stateReg === sendConvert
  convert.io.in.bits.valueBits := encodedReg
  convert.io.out.ready := stateReg === waitConvert
  multiply.io.in.valid :=
    stateReg === sendFactor || stateReg === sendFraction
  multiply.io.in.bits.lhsBits := valueReg
  multiply.io.in.bits.rhsBits := Mux(
    stateReg === sendFactor,
    factorTable(factorReg),
    fractionTable(exponentReg))
  multiply.io.out.ready :=
    stateReg === waitFactor || stateReg === waitFraction

  when(io.in.fire) {
    val legal =
      io.in.bits.isValid &&
        io.in.bits.factor <= 9.U &&
        io.in.bits.exponent <= 10.U &&
        io.in.bits.factor <= io.in.bits.exponent
    when(legal) {
      encodedReg := io.in.bits.encodedBits
      factorReg := io.in.bits.factor
      exponentReg := io.in.bits.exponent
      stateReg := sendConvert
    }.otherwise {
      resultReg.storedBits := 0.U
      resultReg.factor := 0.U
      resultReg.exponent := 0.U
      resultReg.isValid := false.B
      stateReg := result
    }
  }

  when(stateReg === sendConvert && convert.io.in.fire) {
    stateReg := waitConvert
  }
  when(stateReg === waitConvert && convert.io.out.fire) {
    valueReg := convert.io.out.bits.storedBits
    stateReg := sendFactor
  }
  when(stateReg === sendFactor && multiply.io.in.fire) {
    stateReg := waitFactor
  }
  when(stateReg === waitFactor && multiply.io.out.fire) {
    valueReg := multiply.io.out.bits.storedBits
    stateReg := sendFraction
  }
  when(stateReg === sendFraction && multiply.io.in.fire) {
    stateReg := waitFraction
  }
  when(stateReg === waitFraction && multiply.io.out.fire) {
    resultReg.storedBits := multiply.io.out.bits.storedBits
    resultReg.factor := factorReg
    resultReg.exponent := exponentReg
    resultReg.isValid := true.B
    stateReg := result
  }
  when(stateReg === result && io.out.ready) {
    stateReg := idle
  }
}

/** One ALP FP32 decimal encode candidate. */
final class AlpFp32DecimalEncodeRequest extends Bundle {
  val storedBits = UInt(32.W)
  val factor = UInt(4.W)
  val exponent = UInt(4.W)
  val isValid = Bool()
}

/**
  * ALP integer, exact reconstruction candidate, and exception decision.
  *
  * An exception is a legal ALP outcome: the parent stores originalBits and
  * substitutes a non-exception integer before frame-of-reference packing.
  * isValid instead reports malformed factor/exponent input.
  */
final class AlpFp32DecimalEncodeResult extends Bundle {
  val encodedBits = UInt(32.W)
  val reconstructedBits = UInt(32.W)
  val originalBits = UInt(32.W)
  val factor = UInt(4.W)
  val exponent = UInt(4.W)
  val isException = Bool()
  val isValid = Bool()
}

/**
  * Hardware-selected ALP FP32 decimal candidate encoder.
  *
  * The controller composes generic binary32 multiply/add, finite widening,
  * checked toward-zero signed-int32 conversion, and the reciprocal ALP
  * reconstructor. It preserves the pinned operation order, magic-number
  * rounding, special-value policy, and exact reconstruction test. The parent
  * controller remains responsible for sampling, choosing factor/exponent,
  * replacing exceptions, and packing the vector.
  */
class AlpFp32DecimalEncoder(
    val usePipelinedArithmetic: Boolean = false,
    val usePipelinedAddSubtract: Boolean = false) extends Module {
  private val states = Enum(16)
  private val idle = states(0)
  private val sendExponent = states(1)
  private val waitExponent = states(2)
  private val sendFraction = states(3)
  private val waitFraction = states(4)
  private val sendAddMagic = states(5)
  private val waitAddMagic = states(6)
  private val sendSubMagic = states(7)
  private val waitSubMagic = states(8)
  private val sendWiden = states(9)
  private val waitWiden = states(10)
  private val sendTruncate = states(11)
  private val waitTruncate = states(12)
  private val sendReconstruct = states(13)
  private val waitReconstruct = states(14)
  private val result = states(15)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new AlpFp32DecimalEncodeRequest))
    val out = Decoupled(new AlpFp32DecimalEncodeResult)
  })

  private val multiply =
    Module(new AlpFp32MultiplyService(usePipelinedArithmetic))
  private val addSubtract =
    Module(new AlpFp32AddSubtractService(usePipelinedAddSubtract))
  private val widen = Module(new Binary32FiniteToBinary64)
  private val truncate = Module(new Binary64ToSignedInt32TowardZero)
  private val reconstruct =
    Module(new AlpFp32DecimalReconstructor(usePipelinedArithmetic))
  private val exponentTable =
    VecInit(AlpFp32DecimalConstants.exponentBits.map(_.U(32.W)))
  private val fractionTable =
    VecInit(AlpFp32DecimalConstants.fractionBits.map(_.U(32.W)))

  private val stateReg = RegInit(idle)
  private val originalReg = Reg(UInt(32.W))
  private val factorReg = Reg(UInt(4.W))
  private val exponentReg = Reg(UInt(4.W))
  private val valueReg = Reg(UInt(32.W))
  private val encodedReg = Reg(UInt(32.W))
  private val resultReg = Reg(new AlpFp32DecimalEncodeResult)

  io.in.ready := stateReg === idle
  io.out.valid := stateReg === result
  io.out.bits := resultReg

  multiply.io.in.valid :=
    stateReg === sendExponent || stateReg === sendFraction
  multiply.io.in.bits.lhsBits := valueReg
  multiply.io.in.bits.rhsBits := Mux(
    stateReg === sendExponent,
    exponentTable(exponentReg),
    fractionTable(factorReg))
  multiply.io.out.ready :=
    stateReg === waitExponent || stateReg === waitFraction

  addSubtract.io.in.valid :=
    stateReg === sendAddMagic || stateReg === sendSubMagic
  addSubtract.io.in.bits.lhsBits := valueReg
  addSubtract.io.in.bits.rhsBits :=
    AlpFp32DecimalConstants.magicBits.U(32.W)
  addSubtract.io.in.bits.subtract := stateReg === sendSubMagic
  addSubtract.io.out.ready :=
    stateReg === waitAddMagic || stateReg === waitSubMagic

  widen.io.in.valid := stateReg === sendWiden
  widen.io.in.bits.storedBits := valueReg
  widen.io.out.ready := stateReg === waitWiden

  truncate.io.in.valid := stateReg === sendTruncate
  truncate.io.out.ready := stateReg === waitTruncate

  reconstruct.io.in.valid := stateReg === sendReconstruct
  reconstruct.io.in.bits.encodedBits := encodedReg
  reconstruct.io.in.bits.factor := factorReg
  reconstruct.io.in.bits.exponent := exponentReg
  reconstruct.io.in.bits.isValid := true.B
  reconstruct.io.out.ready := stateReg === waitReconstruct

  private def publishException(): Unit = {
    resultReg.encodedBits := 0.U
    resultReg.reconstructedBits := 0.U
    resultReg.originalBits := originalReg
    resultReg.factor := factorReg
    resultReg.exponent := exponentReg
    resultReg.isException := true.B
    resultReg.isValid := true.B
    stateReg := result
  }

  when(io.in.fire) {
    val legal =
      io.in.bits.isValid &&
        io.in.bits.factor <= 9.U &&
        io.in.bits.exponent <= 10.U &&
        io.in.bits.factor <= io.in.bits.exponent
    val special =
      io.in.bits.storedBits(30, 23).andR ||
        io.in.bits.storedBits === "h80000000".U
    originalReg := io.in.bits.storedBits
    factorReg := io.in.bits.factor
    exponentReg := io.in.bits.exponent
    valueReg := io.in.bits.storedBits
    when(!legal) {
      resultReg.encodedBits := 0.U
      resultReg.reconstructedBits := 0.U
      resultReg.originalBits := 0.U
      resultReg.factor := 0.U
      resultReg.exponent := 0.U
      resultReg.isException := false.B
      resultReg.isValid := false.B
      stateReg := result
    }.elsewhen(special) {
      resultReg.encodedBits := 0.U
      resultReg.reconstructedBits := 0.U
      resultReg.originalBits := io.in.bits.storedBits
      resultReg.factor := io.in.bits.factor
      resultReg.exponent := io.in.bits.exponent
      resultReg.isException := true.B
      resultReg.isValid := true.B
      stateReg := result
    }.otherwise {
      stateReg := sendExponent
    }
  }

  when(stateReg === sendExponent && multiply.io.in.fire) {
    stateReg := waitExponent
  }
  when(stateReg === waitExponent && multiply.io.out.fire) {
    valueReg := multiply.io.out.bits.storedBits
    when(multiply.io.out.bits.storedBits(30, 23).andR) {
      publishException()
    }.otherwise {
      stateReg := sendFraction
    }
  }
  when(stateReg === sendFraction && multiply.io.in.fire) {
    stateReg := waitFraction
  }
  when(stateReg === waitFraction && multiply.io.out.fire) {
    valueReg := multiply.io.out.bits.storedBits
    when(multiply.io.out.bits.storedBits(30, 23).andR) {
      publishException()
    }.otherwise {
      stateReg := sendAddMagic
    }
  }
  when(stateReg === sendAddMagic && addSubtract.io.in.fire) {
    stateReg := waitAddMagic
  }
  when(stateReg === waitAddMagic && addSubtract.io.out.fire) {
    valueReg := addSubtract.io.out.bits.storedBits
    stateReg := sendSubMagic
  }
  when(stateReg === sendSubMagic && addSubtract.io.in.fire) {
    stateReg := waitSubMagic
  }
  when(stateReg === waitSubMagic && addSubtract.io.out.fire) {
    valueReg := addSubtract.io.out.bits.storedBits
    when(addSubtract.io.out.bits.storedBits(30, 23).andR) {
      publishException()
    }.otherwise {
      stateReg := sendWiden
    }
  }
  when(stateReg === sendWiden && widen.io.in.fire) {
    stateReg := waitWiden
  }
  when(stateReg === waitWiden && widen.io.out.fire) {
    when(!widen.io.out.bits.isValid) {
      publishException()
    }.otherwise {
      valueReg := widen.io.out.bits.storedBits(31, 0)
      encodedReg := widen.io.out.bits.storedBits(63, 32)
      stateReg := sendTruncate
    }
  }

  // valueReg/encodedReg temporarily hold the low/high binary64 halves.
  truncate.io.in.bits.storedBits := Cat(encodedReg, valueReg)
  when(stateReg === sendTruncate && truncate.io.in.fire) {
    stateReg := waitTruncate
  }
  when(stateReg === waitTruncate && truncate.io.out.fire) {
    when(!truncate.io.out.bits.isValid) {
      publishException()
    }.otherwise {
      encodedReg := truncate.io.out.bits.valueBits
      stateReg := sendReconstruct
    }
  }
  when(stateReg === sendReconstruct && reconstruct.io.in.fire) {
    stateReg := waitReconstruct
  }
  when(stateReg === waitReconstruct && reconstruct.io.out.fire) {
    resultReg.encodedBits := encodedReg
    resultReg.reconstructedBits := reconstruct.io.out.bits.storedBits
    resultReg.originalBits := originalReg
    resultReg.factor := factorReg
    resultReg.exponent := exponentReg
    resultReg.isException :=
      !reconstruct.io.out.bits.isValid ||
        reconstruct.io.out.bits.storedBits =/= originalReg
    resultReg.isValid := true.B
    stateReg := result
  }
  when(stateReg === result && io.out.ready) {
    stateReg := idle
  }
}

object EmitAlpFp32DecimalReconstructor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32DecimalReconstructor,
    Array("--target-dir", "build/alp_fp32_decimal_reconstructor"))
}

object EmitAlpFp32DecimalEncoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32DecimalEncoder,
    Array("--target-dir", "build/alp_fp32_decimal_encoder"))
}

/** Emits the throughput-oriented exact-multiply ALP decimal alternative. */
object EmitAlpFp32DecimalEncoderPipelinedMultiply extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32DecimalEncoder(
      usePipelinedArithmetic = true,
      usePipelinedAddSubtract = false),
    Array("--target-dir", "build/alp_fp32_decimal_encoder_pipelined_multiply"))
}
