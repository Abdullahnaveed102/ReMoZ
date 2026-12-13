/*
 * ReMoZ | sz3 | Sz3VisitFeedbackAdapter
 *
 * - Inputs: in (Sz3InterpolationOperands), feedback (Sz3ReconstructedFeedback).
 * - Outputs: operands (Sz3InterpolationOperands), write (Sz3ReconstructedWrite), error
 *   (StreamStatus).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Preserves one scheduler visit until its reconstructed value can be committed.
  *
  * Prediction and quantization streams intentionally carry no storage address;
  * that keeps those arithmetic modules reusable. This adapter reserves the full
  * operand transaction, releases it once to the arithmetic path, then joins the
  * ordered reconstructed feedback with the reserved frame/index metadata.
  *
  * Only one visit may be outstanding. That serialization is the correctness
  * baseline required by [[Sz3ReconstructedValueBuffer]] and guarantees that a
  * later prediction observes the preceding reconstructed value.
  */
class Sz3VisitFeedbackAdapter(val maxSamples: Int = 64) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096)

  val io = IO(new Bundle {
    val in       = Flipped(Decoupled(new Sz3InterpolationOperands(maxSamples)))
    val operands = Decoupled(new Sz3InterpolationOperands(maxSamples))
    val feedback = Flipped(Decoupled(new Sz3ReconstructedFeedback))
    val write    = Decoupled(new Sz3ReconstructedWrite(maxSamples))
    val error    = Valid(StreamStatus())
  })

  val reservedReg        = Reg(new Sz3InterpolationOperands(maxSamples))
  val feedbackValueReg   = Reg(UInt(Sz3IntConstants.SampleBits.W))
  val occupiedReg        = RegInit(false.B)
  val operandsPendingReg = RegInit(false.B)
  val writePendingReg    = RegInit(false.B)
  val errorValidReg      = RegInit(false.B)

  io.in.ready := !occupiedReg && !errorValidReg

  io.operands.valid := occupiedReg && operandsPendingReg
  io.operands.bits  := reservedReg

  io.feedback.ready :=
    occupiedReg && !operandsPendingReg && !writePendingReg

  io.write.valid       := occupiedReg && writePendingReg
  io.write.bits.frameId := reservedReg.visit.frameId
  io.write.bits.sampleIndex := reservedReg.visit.currentIndex
  io.write.bits.value      := feedbackValueReg
  io.write.bits.frameStart := reservedReg.visit.frameStart
  io.write.bits.frameEnd   := reservedReg.visit.frameEnd

  io.error.valid := errorValidReg
  io.error.bits  := StreamStatus.ProtocolViolation

  // Error is a one-cycle terminal pulse; an enclosing controller resets the
  // graph, while a unit-level user may present a fresh reservation next cycle.
  errorValidReg := false.B

  when(io.in.fire) {
    reservedReg        := io.in.bits
    occupiedReg        := true.B
    operandsPendingReg := true.B
    writePendingReg    := false.B
  }

  when(io.operands.fire) {
    operandsPendingReg := false.B
  }

  when(io.feedback.fire) {
    val markerMismatch =
      io.feedback.bits.frameStart =/= reservedReg.visit.frameStart ||
      io.feedback.bits.frameEnd =/= reservedReg.visit.frameEnd

    when(markerMismatch) {
      occupiedReg        := false.B
      operandsPendingReg := false.B
      writePendingReg    := false.B
      errorValidReg      := true.B
    }.otherwise {
      feedbackValueReg := io.feedback.bits.value
      writePendingReg  := true.B
    }
  }

  when(io.write.fire) {
    occupiedReg        := false.B
    operandsPendingReg := false.B
    writePendingReg    := false.B
  }
}

/** Emits the 64-sample visit/feedback reservation baseline. */
object EmitSz3VisitFeedbackAdapter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3VisitFeedbackAdapter(64),
    Array("--target-dir", "build/sz3_visit_feedback_adapter")
  )
}
