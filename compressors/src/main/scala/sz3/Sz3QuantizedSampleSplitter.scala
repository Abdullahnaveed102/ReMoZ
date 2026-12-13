/*
 * ReMoZ | sz3 | Sz3QuantizedSampleSplitter
 *
 * - Input: in (Sz3QuantizedSample).
 * - Outputs: index, unpredictable, feedback, error.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Decomposes one atomic SZ3 quantizer result into its three natural streams.
  *
  * The dense index and reconstructed-feedback branches are emitted for every
  * input. The sparse unpredictable branch is emitted only for index zero. A
  * one-record reservation tracks each branch independently, so arbitrary
  * downstream stalls cannot duplicate, reorder, or discard any component.
  *
  * The redundant `unpredictable` flag and side field are validated before a
  * record is reserved. Malformed atoms are consumed and reported without
  * releasing partial output.
  */
class Sz3QuantizedSampleSplitter extends Module {
  val io = IO(new Bundle {
    val in            = Flipped(Decoupled(new Sz3QuantizedSample))
    val index         = Decoupled(new Sz3QuantizationIndex)
    val unpredictable = Decoupled(new Sz3UnpredictableValue)
    val feedback      = Decoupled(new Sz3ReconstructedFeedback)
    val error         = Valid(StreamStatus())
  })

  val recordReg = Reg(new Sz3QuantizedSample)
  val occupiedReg = RegInit(false.B)
  val indexPendingReg = RegInit(false.B)
  val unpredictablePendingReg = RegInit(false.B)
  val feedbackPendingReg = RegInit(false.B)

  val indexZero = io.in.bits.quantIndex === 0.U
  val malformed =
    io.in.bits.unpredictable =/= indexZero ||
    (!indexZero && io.in.bits.unpredictableValue =/= 0.U) ||
    (indexZero && io.in.bits.reconstructedValue =/= io.in.bits.unpredictableValue)

  io.in.ready := !occupiedReg

  io.index.valid := occupiedReg && indexPendingReg
  io.index.bits.quantIndex := recordReg.quantIndex
  io.index.bits.frameStart := recordReg.frameStart
  io.index.bits.frameEnd   := recordReg.frameEnd

  io.unpredictable.valid := occupiedReg && unpredictablePendingReg
  io.unpredictable.bits.value := recordReg.unpredictableValue

  io.feedback.valid := occupiedReg && feedbackPendingReg
  io.feedback.bits.value      := recordReg.reconstructedValue
  io.feedback.bits.frameStart := recordReg.frameStart
  io.feedback.bits.frameEnd   := recordReg.frameEnd

  io.error.valid := io.in.fire && malformed
  io.error.bits  := StreamStatus.ProtocolViolation

  when(io.in.fire) {
    when(!malformed) {
      recordReg := io.in.bits
      occupiedReg := true.B
      indexPendingReg := true.B
      unpredictablePendingReg := indexZero
      feedbackPendingReg := true.B
    }
  }

  when(io.index.fire) {
    indexPendingReg := false.B
  }
  when(io.unpredictable.fire) {
    unpredictablePendingReg := false.B
  }
  when(io.feedback.fire) {
    feedbackPendingReg := false.B
  }

  val indexCompletes = !indexPendingReg || io.index.fire
  val unpredictableCompletes =
    !unpredictablePendingReg || io.unpredictable.fire
  val feedbackCompletes = !feedbackPendingReg || io.feedback.fire
  when(occupiedReg && indexCompletes &&
      unpredictableCompletes && feedbackCompletes) {
    occupiedReg := false.B
    indexPendingReg := false.B
    unpredictablePendingReg := false.B
    feedbackPendingReg := false.B
  }
}

/** Emits the SZ3 dense/sparse/feedback splitter baseline. */
object EmitSz3QuantizedSampleSplitter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3QuantizedSampleSplitter,
    Array("--target-dir", "build/sz3_quantized_sample_splitter")
  )
}
