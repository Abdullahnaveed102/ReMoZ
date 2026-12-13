/*
 * ReMoZ | sz3 | Sz3RecoverySampleJoiner
 *
 * - Inputs: prediction, index, unpredictable.
 * - Outputs: out (Sz3RecoverySample), error (StreamStatus).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Joins decoder prediction, dense quantization index, and sparse raw value.
  *
  * Prediction and index metadata must agree exactly. A nonzero index produces
  * canonical zero side data without consuming the unpredictable stream. Index
  * zero waits for and atomically consumes the next sparse value. This mirrors
  * the local reference's `quant_indices` and `unpred` array traversal while
  * allowing all three hardware inputs to stall independently.
  *
  * A marker mismatch is immediately consumed and reported so malformed inputs
  * cannot leak a partial recovery transaction. The enclosing frame controller
  * is responsible for resetting its input streams after any terminal error.
  */
class Sz3RecoverySampleJoiner extends Module {
  val io = IO(new Bundle {
    val prediction    = Flipped(Decoupled(new Sz3PredictionSample))
    val index         = Flipped(Decoupled(new Sz3QuantizationIndex))
    val unpredictable = Flipped(Decoupled(new Sz3UnpredictableValue))
    val out           = Decoupled(new Sz3RecoverySample)
    val error         = Valid(StreamStatus())
  })

  val pairValid = io.prediction.valid && io.index.valid
  val needsUnpredictable = io.index.bits.quantIndex === 0.U
  val metadataMismatch =
    io.prediction.bits.frameStart =/= io.index.bits.frameStart ||
    io.prediction.bits.frameEnd =/= io.index.bits.frameEnd
  val operandsAvailable =
    pairValid && (!needsUnpredictable || io.unpredictable.valid)

  io.out.valid := operandsAvailable && !metadataMismatch
  io.out.bits.quantIndex := io.index.bits.quantIndex
  io.out.bits.predictedValue := io.prediction.bits.predictedValue
  io.out.bits.unpredictableValue := Mux(
    needsUnpredictable,
    io.unpredictable.bits.value,
    0.U
  )
  io.out.bits.frameStart := io.index.bits.frameStart
  io.out.bits.frameEnd   := io.index.bits.frameEnd

  // Metadata is already irreparable; do not wait for a missing sparse value.
  val retirePair = Mux(
    metadataMismatch,
    pairValid,
    operandsAvailable && io.out.ready
  )
  io.prediction.ready := io.index.valid && retirePair
  io.index.ready := io.prediction.valid && retirePair
  io.unpredictable.ready :=
    pairValid && needsUnpredictable &&
    Mux(metadataMismatch, true.B, io.out.ready)

  io.error.valid := pairValid && metadataMismatch
  io.error.bits  := StreamStatus.ProtocolViolation
}

/** Emits the SZ3 inverse dense/sparse stream joiner baseline. */
object EmitSz3RecoverySampleJoiner extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3RecoverySampleJoiner,
    Array("--target-dir", "build/sz3_recovery_sample_joiner")
  )
}
