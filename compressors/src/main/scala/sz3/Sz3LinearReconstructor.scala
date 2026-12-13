/*
 * ReMoZ | sz3 | Sz3LinearReconstructor
 *
 * Inverse arithmetic for Sz3LinearQuantizer.
 * - Definitions: Sz3LinearReconstructorIO, EmitSz3LinearReconstructor.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Shared transaction contract for baseline and pipelined reconstruction. */
class Sz3LinearReconstructorIO extends Bundle {
  val cfg   = Flipped(Decoupled(new Sz3IntQuantizerConfig))
  val in    = Flipped(Decoupled(new Sz3RecoverySample))
  val out   = Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
  val error = Valid(StreamStatus())
}

/**
  * Inverse arithmetic for [[Sz3LinearQuantizer]].
  *
  * A nonzero index reconstructs
  * `prediction + 2 * (index - 32768) * absErrorBound`. Index zero selects the
  * supplied unpredictable value. Predictable values are required to carry a
  * canonical zero side-stream field, and an impossible signed-int32 result is
  * consumed as `ArithmeticOverflow` without releasing a sample.
  */
class Sz3LinearReconstructor extends Module {
  private val wideBits = 66

  val io = IO(new Sz3LinearReconstructorIO)

  val configuredReg = RegInit(false.B)
  val frameOpenReg  = RegInit(false.B)
  val frameIdReg    = RegInit(0.U(16.W))
  val errorBoundReg = RegInit(1.U(32.W))

  val unpredictable = io.in.bits.quantIndex === 0.U
  val belowRadius =
    io.in.bits.quantIndex < Sz3IntConstants.QuantRadius.U
  val halfIndex = Mux(
    belowRadius,
    Sz3IntConstants.QuantRadius.U - io.in.bits.quantIndex,
    io.in.bits.quantIndex - Sz3IntConstants.QuantRadius.U
  )
  val displacementMagnitude = (halfIndex * errorBoundReg) << 1
  val signedMagnitude =
    Cat(0.U(1.W), displacementMagnitude).asSInt.pad(wideBits)
  val signedDisplacement =
    Mux(belowRadius, -signedMagnitude, signedMagnitude)
  val predictedWide =
    io.in.bits.predictedValue.asSInt.pad(wideBits)
  val candidate = predictedWide + signedDisplacement

  val minimumInt32 = (-(BigInt(1) << 31)).S(wideBits.W)
  val maximumInt32 = ((BigInt(1) << 31) - 1).S(wideBits.W)
  val overflow = !unpredictable &&
    (candidate < minimumInt32 || candidate > maximumInt32)

  io.cfg.ready := !configuredReg
  io.out.valid := configuredReg && io.in.valid && !overflow
  io.in.ready := configuredReg &&
    Mux(overflow, true.B, io.out.ready)

  io.out.bits.samples(0) := Mux(
    unpredictable,
    io.in.bits.unpredictableValue,
    candidate(Sz3IntConstants.SampleBits - 1, 0).asUInt
  )
  io.out.bits.nSamples   := 1.U
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.error.valid         := configuredReg && io.in.fire && overflow
  io.error.bits          := StreamStatus.ArithmeticOverflow

  when(io.cfg.fire) {
    assert(io.cfg.bits.absErrorBound =/= 0.U,
      "Sz3LinearReconstructor: absErrorBound must be positive")
    configuredReg := true.B
    frameOpenReg  := false.B
    frameIdReg    := io.cfg.bits.frameId
    errorBoundReg := io.cfg.bits.absErrorBound
  }

  when(io.in.fire) {
    assert(io.in.bits.frameStart === !frameOpenReg,
      "Sz3LinearReconstructor: frameStart must mark exactly the first sample")
    when(!unpredictable) {
      assert(io.in.bits.unpredictableValue === 0.U,
        "Sz3LinearReconstructor: predictable indices require canonical zero side data")
    }

    when(overflow || io.in.bits.frameEnd) {
      configuredReg := false.B
      frameOpenReg  := false.B
      frameIdReg    := 0.U
      errorBoundReg := 1.U
    }.otherwise {
      frameOpenReg := true.B
    }
  }
}

/** Emits the first SZ3 integer inverse-quantizer RTL baseline. */
object EmitSz3LinearReconstructor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3LinearReconstructor,
    Array("--target-dir", "build/sz3_linear_reconstructor")
  )
}
