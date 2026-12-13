/*
 * ReMoZ | sz3 | Sz3Binary32InterpolationPredictor
 *
 * - Input: in (Sz3Binary32PredictionRequest).
 * - Output: out (Sz3Binary32PredictionResult).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{StreamStatus, Sz3InterpolationKind}
import modularhwcomp.quantization.{Binary32AddSubRneIterative, Binary32MulRneIterative}

/** One self-contained SZ3 binary32 interpolation request. */
final class Sz3Binary32PredictionRequest extends Bundle {
  val originalBits = UInt(32.W)
  val firstBits = UInt(32.W)
  val secondBits = UInt(32.W)
  val kind = Sz3InterpolationKind()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * One prediction result. Arithmetic flags use the standard invalid, infinite,
  * overflow, underflow, and inexact HardFloat ordering from bit four to zero.
  */
final class Sz3Binary32PredictionResult extends Bundle {
  val originalBits = UInt(32.W)
  val predictedBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * Family-specific IEEE-binary32 predictor for the bounded anchor-free SZ3
  * one-dimensional traversal.
  *
  * The predictor composes the generic correctly-rounded iterative add/subtract
  * and iterative multiply services. The two arithmetic paths deliberately
  * trade initiation interval for shorter portable timing paths. Linear visits
  * compute RNE(RNE(a+b)*0.5); extrapolation
  * visits compute RNE(RNE(-0.5*a)+RNE(1.5*b)), with no contraction. Zero and
  * copy-left visits are exact bit-level selections. Their unused operands must
  * be canonical +0 so malformed integration records cannot silently pass.
  *
  * One request is active at a time and one registered result is retained under
  * arbitrary backpressure. IEEE arithmetic exceptions are reported alongside
  * the result rather than turned into protocol failures; the downstream
  * quantizer decides whether such a sample must use raw unpredictable storage.
  */
class Sz3Binary32InterpolationPredictor(
    val expediteExactNormalScale: Boolean = false
) extends Module {
  def this() = this(false)
  private object State extends ChiselEnum {
    val Idle, LaunchLinearAdd, WaitLinearAdd, LaunchLinearMul,
        WaitLinearMul, LaunchExtrapFirstMul, WaitExtrapFirstMul,
        LaunchExtrapSecondMul, WaitExtrapSecondMul,
        LaunchExtrapAdd, WaitExtrapAdd, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Sz3Binary32PredictionRequest))
    val out = Decoupled(new Sz3Binary32PredictionResult)
  })

  private val addSub = Module(new Binary32AddSubRneIterative)
  private val multiply = Module(new Binary32MulRneIterative(expediteExactNormalScale))
  private val stateReg = RegInit(Idle)
  private val requestReg = Reg(new Sz3Binary32PredictionRequest)
  private val resultReg = Reg(new Sz3Binary32PredictionResult)
  private val firstProductReg = Reg(UInt(32.W))
  private val secondProductReg = Reg(UInt(32.W))
  private val flagsReg = RegInit(0.U(5.W))

  addSub.io.in.valid := false.B
  addSub.io.in.bits.lhsBits := 0.U
  addSub.io.in.bits.rhsBits := 0.U
  addSub.io.in.bits.subtract := false.B
  addSub.io.out.ready := false.B

  multiply.io.in.valid := false.B
  multiply.io.in.bits.lhsBits := 0.U
  multiply.io.in.bits.rhsBits := 0.U
  multiply.io.out.ready := false.B

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private def publish(
      prediction: UInt,
      flags: UInt,
      valid: Bool,
      status: StreamStatus.Type
  ): Unit = {
    resultReg.originalBits := Mux(valid, requestReg.originalBits, 0.U)
    resultReg.predictedBits := Mux(valid, prediction, 0.U)
    resultReg.arithmeticExceptionFlags := Mux(valid, flags, 0.U)
    resultReg.isValid := valid
    resultReg.status := status
    resultReg.frameStart := Mux(valid, requestReg.frameStart, false.B)
    resultReg.frameEnd := Mux(valid, requestReg.frameEnd, false.B)
    stateReg := Result
  }

  when(io.in.fire) {
    requestReg := io.in.bits
    flagsReg := 0.U
    val zeroVisit = io.in.bits.kind === Sz3InterpolationKind.Zero
    val copyVisit = io.in.bits.kind === Sz3InterpolationKind.CopyLeft
    val zeroCanonical = io.in.bits.firstBits === 0.U &&
      io.in.bits.secondBits === 0.U && io.in.bits.frameStart
    val copyCanonical = io.in.bits.secondBits === 0.U
    val malformed = (zeroVisit && !zeroCanonical) ||
      (copyVisit && !copyCanonical)

    when(malformed) {
      resultReg.originalBits := 0.U
      resultReg.predictedBits := 0.U
      resultReg.arithmeticExceptionFlags := 0.U
      resultReg.isValid := false.B
      resultReg.status := StreamStatus.ProtocolViolation
      resultReg.frameStart := false.B
      resultReg.frameEnd := false.B
      stateReg := Result
    }.elsewhen(zeroVisit) {
      resultReg.originalBits := io.in.bits.originalBits
      resultReg.predictedBits := 0.U
      resultReg.arithmeticExceptionFlags := 0.U
      resultReg.isValid := true.B
      resultReg.status := StreamStatus.Success
      resultReg.frameStart := io.in.bits.frameStart
      resultReg.frameEnd := io.in.bits.frameEnd
      stateReg := Result
    }.elsewhen(copyVisit) {
      resultReg.originalBits := io.in.bits.originalBits
      resultReg.predictedBits := io.in.bits.firstBits
      resultReg.arithmeticExceptionFlags := 0.U
      resultReg.isValid := true.B
      resultReg.status := StreamStatus.Success
      resultReg.frameStart := io.in.bits.frameStart
      resultReg.frameEnd := io.in.bits.frameEnd
      stateReg := Result
    }.elsewhen(io.in.bits.kind === Sz3InterpolationKind.Linear) {
      stateReg := LaunchLinearAdd
    }.otherwise {
      stateReg := LaunchExtrapFirstMul
    }
  }

  when(stateReg === LaunchLinearAdd) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits := requestReg.firstBits
    addSub.io.in.bits.rhsBits := requestReg.secondBits
    when(addSub.io.in.fire) {
      stateReg := WaitLinearAdd
    }
  }
  when(stateReg === WaitLinearAdd) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      firstProductReg := addSub.io.out.bits.storedBits
      flagsReg := addSub.io.out.bits.exceptionFlags
      stateReg := LaunchLinearMul
    }
  }
  when(stateReg === LaunchLinearMul) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := firstProductReg
    multiply.io.in.bits.rhsBits := "h3f000000".U // +0.5
    when(multiply.io.in.fire) {
      stateReg := WaitLinearMul
    }
  }
  when(stateReg === WaitLinearMul) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.fire) {
      publish(
        multiply.io.out.bits.storedBits,
        flagsReg | multiply.io.out.bits.exceptionFlags,
        true.B,
        StreamStatus.Success
      )
    }
  }

  when(stateReg === LaunchExtrapFirstMul) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := requestReg.firstBits
    multiply.io.in.bits.rhsBits := "hbf000000".U // -0.5
    when(multiply.io.in.fire) {
      stateReg := WaitExtrapFirstMul
    }
  }
  when(stateReg === WaitExtrapFirstMul) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.fire) {
      firstProductReg := multiply.io.out.bits.storedBits
      flagsReg := multiply.io.out.bits.exceptionFlags
      stateReg := LaunchExtrapSecondMul
    }
  }
  when(stateReg === LaunchExtrapSecondMul) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := requestReg.secondBits
    multiply.io.in.bits.rhsBits := "h3fc00000".U // +1.5
    when(multiply.io.in.fire) {
      stateReg := WaitExtrapSecondMul
    }
  }
  when(stateReg === WaitExtrapSecondMul) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.fire) {
      secondProductReg := multiply.io.out.bits.storedBits
      flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
      stateReg := LaunchExtrapAdd
    }
  }
  when(stateReg === LaunchExtrapAdd) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits := firstProductReg
    addSub.io.in.bits.rhsBits := secondProductReg
    when(addSub.io.in.fire) {
      stateReg := WaitExtrapAdd
    }
  }
  when(stateReg === WaitExtrapAdd) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      publish(
        addSub.io.out.bits.storedBits,
        flagsReg | addSub.io.out.bits.exceptionFlags,
        true.B,
        StreamStatus.Success
      )
    }
  }

  when(io.out.fire) {
    stateReg := Idle
  }
}

/** Emits the family-specific binary32 linear/extrapolation predictor. */
object EmitSz3Binary32InterpolationPredictor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32InterpolationPredictor,
    Array("--target-dir", "build/sz3_binary32_interpolation_predictor")
  )
}
