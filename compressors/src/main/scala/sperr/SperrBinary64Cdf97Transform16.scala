/*
 * ReMoZ | sperr | SperrBinary64Cdf97Transform16
 *
 * - Input: in (SampleBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.protocol.{SampleBeat, StreamStatus}
import modularhwcomp.quantization.{
  Binary64MulRne, Binary64SymmetricLiftingUpdate}

/**
  * One exact SPERR/QccPack CDF9/7 transform over 16 binary64 samples.
  *
  * Forward operation gathers even samples before odd samples, applies the four
  * pinned lifting stages in upstream order, scales the low/high halves, and
  * emits the gathered coefficients. Inverse operation reverses every rounded
  * arithmetic operation and scatters the reconstructed samples. Endpoint
  * symmetry is expressed by duplicated neighbors, so the reusable lifting
  * primitive remains independent of vector length and boundary policy.
  *
  * The controller deliberately serializes the operations. This first
  * reference-faithful architecture prioritizes exact stored-bit agreement and
  * a small reusable arithmetic footprint; later characterization can decide
  * whether additional arithmetic lanes are justified.
  */
class SperrBinary64Cdf97Transform16(val inverse: Boolean = false)
    extends Module {
  private object State extends ChiselEnum {
    val Load, SubmitLift, WaitLift, SubmitScale, WaitScale, Output = Value
  }
  private object Phase extends ChiselEnum {
    val ForwardAlpha, ForwardBeta, ForwardGamma, ForwardDelta,
        ForwardOddScale, InverseOddScale, InverseDelta, InverseGamma,
        InverseBeta, InverseAlpha = Value
  }
  import Phase._
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, 64)))
    val out = Decoupled(new SampleBeat(1, 64))
    val error = Valid(StreamStatus())
  })

  private val lifting = Module(new Binary64SymmetricLiftingUpdate)
  private val multiply = Module(new Binary64MulRne)
  private val values = Reg(Vec(16, UInt(64.W)))
  private val stateReg = RegInit(Load)
  private val phaseReg = RegInit(
    if (inverse) InverseOddScale else ForwardAlpha)
  private val inputIndexReg = RegInit(0.U(4.W))
  private val operationIndexReg = RegInit(0.U(3.W))
  private val outputIndexReg = RegInit(0.U(4.W))

  private val expectedFrameStart = inputIndexReg === 0.U
  private val expectedFrameEnd = inputIndexReg === 15.U
  private val inputShapeValid =
    io.in.bits.nSamples === 1.U &&
      io.in.bits.frameStart === expectedFrameStart &&
      io.in.bits.frameEnd === expectedFrameEnd &&
      io.in.bits.samples(0)(62, 52) =/= 2047.U

  io.in.ready := stateReg === Load
  io.error.valid := stateReg === Load && io.in.valid &&
    io.in.ready && !inputShapeValid
  io.error.bits := StreamStatus.ProtocolViolation

  private val evenIndex = operationIndexReg
  private val oddIndex = 8.U + operationIndexReg
  private val nextEvenIndex = Mux(
    operationIndexReg === 7.U, 7.U, operationIndexReg + 1.U)
  private val leftOddIndex = 8.U + Mux(
    operationIndexReg === 0.U, 0.U, operationIndexReg - 1.U)
  private val rightOddIndex = 8.U + Mux(
    operationIndexReg === 7.U, 7.U, operationIndexReg)
  private val oddCentered =
    phaseReg === ForwardAlpha || phaseReg === ForwardGamma ||
      phaseReg === InverseGamma || phaseReg === InverseAlpha
  private val liftCenterIndex = Mux(oddCentered, oddIndex, evenIndex)
  private val liftLeftIndex = Mux(
    oddCentered, evenIndex, leftOddIndex)
  private val liftRightIndex = Mux(
    oddCentered, nextEvenIndex, rightOddIndex)
  private val liftCoefficient = MuxLookup(
    phaseReg.asUInt,
    SperrFp32TwoDimensionalProfile.AlphaBits.U(64.W),
    Seq(
      ForwardBeta.asUInt ->
        SperrFp32TwoDimensionalProfile.BetaBits.U(64.W),
      InverseBeta.asUInt ->
        SperrFp32TwoDimensionalProfile.BetaBits.U(64.W),
      ForwardGamma.asUInt ->
        SperrFp32TwoDimensionalProfile.GammaBits.U(64.W),
      InverseGamma.asUInt ->
        SperrFp32TwoDimensionalProfile.GammaBits.U(64.W),
      ForwardDelta.asUInt ->
        SperrFp32TwoDimensionalProfile.DeltaBits.U(64.W),
      InverseDelta.asUInt ->
        SperrFp32TwoDimensionalProfile.DeltaBits.U(64.W)))
  private val inverseLift =
    phaseReg === InverseDelta || phaseReg === InverseGamma ||
      phaseReg === InverseBeta || phaseReg === InverseAlpha

  lifting.io.in.valid := stateReg === SubmitLift
  lifting.io.in.bits.centerBits := values(liftCenterIndex)
  lifting.io.in.bits.leftBits := values(liftLeftIndex)
  lifting.io.in.bits.rightBits := values(liftRightIndex)
  lifting.io.in.bits.coefficientBits := liftCoefficient
  lifting.io.in.bits.subtractProduct := inverseLift
  lifting.io.out.ready := stateReg === WaitLift

  private val scaleIndex = Mux(
    phaseReg === ForwardOddScale || phaseReg === InverseOddScale,
    oddIndex, evenIndex)
  private val negativeEpsilon =
    (SperrFp32TwoDimensionalProfile.EpsilonBits ^ (BigInt(1) << 63)).U(64.W)
  private val negativeInverseEpsilon =
    (SperrFp32TwoDimensionalProfile.InverseEpsilonBits ^
      (BigInt(1) << 63)).U(64.W)
  private val scaleCoefficient = MuxLookup(
    phaseReg.asUInt,
    SperrFp32TwoDimensionalProfile.EpsilonBits.U(64.W),
    Seq(
      ForwardOddScale.asUInt -> negativeInverseEpsilon,
      InverseOddScale.asUInt -> negativeEpsilon,
      InverseDelta.asUInt ->
        SperrFp32TwoDimensionalProfile.InverseEpsilonBits.U(64.W)))

  multiply.io.in.valid := stateReg === SubmitScale
  multiply.io.in.bits.lhsBits := values(scaleIndex)
  multiply.io.in.bits.rhsBits := scaleCoefficient
  multiply.io.out.ready := stateReg === WaitScale

  private val inverseOutputIndex = Mux(
    outputIndexReg(0), 8.U + outputIndexReg(3, 1), outputIndexReg(3, 1))
  private val selectedOutputIndex =
    if (inverse) inverseOutputIndex else outputIndexReg
  io.out.valid := stateReg === Output
  io.out.bits.samples(0) := values(selectedOutputIndex)
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := outputIndexReg === 0.U
  io.out.bits.frameEnd := outputIndexReg === 15.U

  when(io.in.fire) {
    when(!inputShapeValid) {
      inputIndexReg := 0.U
      operationIndexReg := 0.U
      stateReg := Load
    }.otherwise {
      val gatheredIndex = Mux(
        inputIndexReg(0), 8.U + inputIndexReg(3, 1), inputIndexReg(3, 1))
      val destination = if (inverse) inputIndexReg else gatheredIndex
      values(destination) := io.in.bits.samples(0)
      when(inputIndexReg === 15.U) {
        operationIndexReg := 0.U
        phaseReg := (if (inverse) InverseOddScale else ForwardAlpha)
        stateReg := (if (inverse) SubmitScale else SubmitLift)
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
      }
    }
  }

  when(stateReg === SubmitLift && lifting.io.in.ready) {
    stateReg := WaitLift
  }

  when(stateReg === WaitLift && lifting.io.out.valid) {
    values(liftCenterIndex) := lifting.io.out.bits.storedBits
    switch(phaseReg) {
      is(ForwardAlpha) {
        when(operationIndexReg === 7.U) {
          operationIndexReg := 0.U
          phaseReg := ForwardBeta
        }.otherwise { operationIndexReg := operationIndexReg + 1.U }
        stateReg := SubmitLift
      }
      is(ForwardBeta) {
        when(operationIndexReg === 7.U) {
          operationIndexReg := 0.U
          phaseReg := ForwardGamma
        }.otherwise { operationIndexReg := operationIndexReg + 1.U }
        stateReg := SubmitLift
      }
      is(ForwardGamma) {
        when(operationIndexReg === 7.U) {
          operationIndexReg := 0.U
          phaseReg := ForwardDelta
        }.otherwise { operationIndexReg := operationIndexReg + 1.U }
        stateReg := SubmitLift
      }
      is(ForwardDelta) {
        stateReg := SubmitScale
      }
      is(InverseDelta) {
        when(operationIndexReg === 7.U) {
          operationIndexReg := 0.U
          phaseReg := InverseGamma
          stateReg := SubmitLift
        }.otherwise {
          operationIndexReg := operationIndexReg + 1.U
          stateReg := SubmitScale
        }
      }
      is(InverseGamma) {
        when(operationIndexReg === 7.U) {
          operationIndexReg := 0.U
          phaseReg := InverseBeta
        }.otherwise { operationIndexReg := operationIndexReg + 1.U }
        stateReg := SubmitLift
      }
      is(InverseBeta) {
        when(operationIndexReg === 7.U) {
          operationIndexReg := 0.U
          phaseReg := InverseAlpha
        }.otherwise { operationIndexReg := operationIndexReg + 1.U }
        stateReg := SubmitLift
      }
      is(InverseAlpha) {
        when(operationIndexReg === 7.U) {
          outputIndexReg := 0.U
          stateReg := Output
        }.otherwise {
          operationIndexReg := operationIndexReg + 1.U
          stateReg := SubmitLift
        }
      }
    }
  }

  when(stateReg === SubmitScale && multiply.io.in.ready) {
    stateReg := WaitScale
  }

  when(stateReg === WaitScale && multiply.io.out.valid) {
    values(scaleIndex) := multiply.io.out.bits.storedBits
    switch(phaseReg) {
      is(ForwardDelta) {
        when(operationIndexReg === 7.U) {
          operationIndexReg := 0.U
          phaseReg := ForwardOddScale
          stateReg := SubmitScale
        }.otherwise {
          operationIndexReg := operationIndexReg + 1.U
          stateReg := SubmitLift
        }
      }
      is(ForwardOddScale) {
        when(operationIndexReg === 7.U) {
          outputIndexReg := 0.U
          stateReg := Output
        }.otherwise {
          operationIndexReg := operationIndexReg + 1.U
          stateReg := SubmitScale
        }
      }
      is(InverseOddScale) {
        when(operationIndexReg === 7.U) {
          operationIndexReg := 0.U
          phaseReg := InverseDelta
        }.otherwise { operationIndexReg := operationIndexReg + 1.U }
        stateReg := SubmitScale
      }
      is(InverseDelta) {
        stateReg := SubmitLift
      }
    }
  }

  when(io.out.fire) {
    when(outputIndexReg === 15.U) {
      inputIndexReg := 0.U
      operationIndexReg := 0.U
      stateReg := Load
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
    }
  }
}

object EmitSperrBinary64Cdf97Forward16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrBinary64Cdf97Transform16(inverse = false),
    Array("--target-dir", "build/sperr_binary64_cdf97_forward16"))
}

object EmitSperrBinary64Cdf97Inverse16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrBinary64Cdf97Transform16(inverse = true),
    Array("--target-dir", "build/sperr_binary64_cdf97_inverse16"))
}
