/*
 * ReMoZ | sz3 | Sz3LinearReconstructorPipelined
 *
 * Two-stage timing candidate for Sz3LinearReconstructor.
 * - Definitions: Sz3LinearReconstructorSelectable, EmitSz3LinearReconstructorPipelined.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Two-stage timing candidate for [[Sz3LinearReconstructor]].
  *
  * The baseline evaluates multiplication, signed reconstruction, range checks,
  * and frame-state feedback in one cycle. This version first registers the
  * displacement product, then registers the reconstructed value and overflow
  * decision. Output backpressure is isolated from both arithmetic stages.
  *
  * Only one sample may be in the arithmetic stages while its overflow status
  * is unresolved. This preserves the baseline guarantee that no later sample
  * is accepted after an overflowing transaction. The resulting minimum
  * latency is two cycles and the initiation interval is two cycles.
  */
class Sz3LinearReconstructorPipelined extends Module {
  private val wideBits = 66
  private val magnitudeBits =
    Sz3IntConstants.QuantIndexBits + Sz3IntConstants.SampleBits + 1

  val io = IO(new Sz3LinearReconstructorIO)

  val configuredReg  = RegInit(false.B)
  val frameOpenReg   = RegInit(false.B)
  val inputClosedReg = RegInit(false.B)
  val frameIdReg     = RegInit(0.U(16.W))
  val errorBoundReg  = RegInit(1.U(32.W))

  val productValidReg = RegInit(false.B)
  val productReg = Reg(new Bundle {
    val unpredictable = Bool()
    val belowRadius = Bool()
    val displacementMagnitude = UInt(magnitudeBits.W)
    val predictedValue = UInt(Sz3IntConstants.SampleBits.W)
    val unpredictableValue = UInt(Sz3IntConstants.SampleBits.W)
    val frameStart = Bool()
    val frameEnd = Bool()
  })

  val resultValidReg = RegInit(false.B)
  val resultOverflowReg = RegInit(false.B)
  val resultReg =
    Reg(new SampleBeat(1, Sz3IntConstants.SampleBits))

  // Stage two performs sign application, addition, and range checking from
  // registered operands. Its decision is registered before affecting ready.
  val signedMagnitude =
    Cat(0.U(1.W), productReg.displacementMagnitude).asSInt.pad(wideBits)
  val signedDisplacement =
    Mux(productReg.belowRadius, -signedMagnitude, signedMagnitude)
  val predictedWide =
    productReg.predictedValue.asSInt.pad(wideBits)
  val candidate = predictedWide + signedDisplacement

  val minimumInt32 = (-(BigInt(1) << 31)).S(wideBits.W)
  val maximumInt32 = ((BigInt(1) << 31) - 1).S(wideBits.W)
  val productOverflow = !productReg.unpredictable &&
    (candidate < minimumInt32 || candidate > maximumInt32)

  io.out.valid := resultValidReg && !resultOverflowReg
  io.out.bits := resultReg
  io.error.valid := resultValidReg && resultOverflowReg
  io.error.bits := StreamStatus.ArithmeticOverflow

  // Errors retire without output backpressure. A safe nonterminal result may
  // retire while the next input enters the now-empty product stage, yielding
  // the documented two-cycle initiation interval.
  val resultRetires =
    resultValidReg && (resultOverflowReg || io.out.ready)
  val safeNonterminalRetire =
    resultRetires && !resultOverflowReg && !resultReg.frameEnd

  io.cfg.ready :=
    !configuredReg && !productValidReg && !resultValidReg
  io.in.ready := configuredReg && !inputClosedReg &&
    !productValidReg && (!resultValidReg || safeNonterminalRetire)

  when(io.cfg.fire) {
    assert(io.cfg.bits.absErrorBound =/= 0.U,
      "Sz3LinearReconstructorPipelined: absErrorBound must be positive")
    configuredReg := true.B
    frameOpenReg := false.B
    inputClosedReg := false.B
    frameIdReg := io.cfg.bits.frameId
    errorBoundReg := io.cfg.bits.absErrorBound
  }

  when(resultRetires) {
    resultValidReg := false.B
    when(resultOverflowReg || resultReg.frameEnd) {
      configuredReg := false.B
      frameOpenReg := false.B
      inputClosedReg := false.B
      frameIdReg := 0.U
      errorBoundReg := 1.U
    }
  }

  // Product entries always advance into an empty result stage; input is
  // blocked while productValidReg is set, so overflow remains precise.
  when(productValidReg && !resultValidReg) {
    productValidReg := false.B
    resultValidReg := true.B
    resultOverflowReg := productOverflow
    resultReg.samples(0) := Mux(
      productReg.unpredictable,
      productReg.unpredictableValue,
      candidate(Sz3IntConstants.SampleBits - 1, 0).asUInt
    )
    resultReg.nSamples := 1.U
    resultReg.frameStart := productReg.frameStart
    resultReg.frameEnd := productReg.frameEnd
  }

  when(io.in.fire) {
    val unpredictable = io.in.bits.quantIndex === 0.U
    val belowRadius =
      io.in.bits.quantIndex < Sz3IntConstants.QuantRadius.U
    val halfIndex = Mux(
      belowRadius,
      Sz3IntConstants.QuantRadius.U - io.in.bits.quantIndex,
      io.in.bits.quantIndex - Sz3IntConstants.QuantRadius.U
    )

    assert(io.in.bits.frameStart === !frameOpenReg,
      "Sz3LinearReconstructorPipelined: frameStart must mark exactly the first sample")
    when(!unpredictable) {
      assert(io.in.bits.unpredictableValue === 0.U,
        "Sz3LinearReconstructorPipelined: predictable indices require canonical zero side data")
    }

    productValidReg := true.B
    productReg.unpredictable := unpredictable
    productReg.belowRadius := belowRadius
    productReg.displacementMagnitude := Mux(
      unpredictable,
      0.U,
      (halfIndex * errorBoundReg) << 1
    )
    productReg.predictedValue := io.in.bits.predictedValue
    productReg.unpredictableValue := io.in.bits.unpredictableValue
    productReg.frameStart := io.in.bits.frameStart
    productReg.frameEnd := io.in.bits.frameEnd

    when(io.in.bits.frameEnd) {
      frameOpenReg := false.B
      inputClosedReg := true.B
    }.otherwise {
      frameOpenReg := true.B
    }
  }
}

/** Compile-time selector retaining one inverse-quantizer transaction contract. */
class Sz3LinearReconstructorSelectable(
    val usePipelined: Boolean = false
) extends Module {
  val io = IO(new Sz3LinearReconstructorIO)

  if (usePipelined) {
    val implementation = Module(new Sz3LinearReconstructorPipelined)
    implementation.io.cfg <> io.cfg
    implementation.io.in <> io.in
    io.out <> implementation.io.out
    io.error := implementation.io.error
  } else {
    val implementation = Module(new Sz3LinearReconstructor)
    implementation.io.cfg <> io.cfg
    implementation.io.in <> io.in
    io.out <> implementation.io.out
    io.error := implementation.io.error
  }
}

/** Emits the two-stage SZ3 inverse-quantizer timing candidate. */
object EmitSz3LinearReconstructorPipelined extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3LinearReconstructorPipelined,
    Array("--target-dir", "build/sz3_linear_reconstructor_pipelined")
  )
}
