/*
 * ReMoZ | sz3 | Sz3Binary32RecoverySampleJoiner
 *
 * - Inputs: prediction, index, unpredictable.
 * - Outputs: out (Sz3Binary32RecoverySample), error (StreamStatus).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{
  StreamStatus,
  Sz3QuantizationIndex,
  Sz3UnpredictableValue
}

/**
  * Joins a regenerated binary32 prediction with dense and sparse decoder data.
  *
  * Prediction and index markers must agree. A nonzero index creates canonical
  * zero side data without consuming the sparse stream; index zero atomically
  * consumes the next raw 32-bit stored pattern. The prediction's arithmetic
  * flags and validity travel into the reconstructor rather than being erased by
  * the legacy signed-int32 integration record.
  *
  * Malformed metadata or an invalid prediction is consumed and reported without
  * releasing a partial recovery record. An enclosing frame controller resets
  * its graph after this terminal diagnostic.
  */
class Sz3Binary32RecoverySampleJoiner extends Module {
  val io = IO(new Bundle {
    val prediction = Flipped(Decoupled(new Sz3Binary32PredictionResult))
    val index = Flipped(Decoupled(new Sz3QuantizationIndex))
    val unpredictable = Flipped(Decoupled(new Sz3UnpredictableValue))
    val out = Decoupled(new Sz3Binary32RecoverySample)
    val error = Valid(StreamStatus())
  })

  private val pairValid = io.prediction.valid && io.index.valid
  private val needsUnpredictable = io.index.bits.quantIndex === 0.U
  private val metadataMismatch =
    io.prediction.bits.frameStart =/= io.index.bits.frameStart ||
      io.prediction.bits.frameEnd =/= io.index.bits.frameEnd
  private val predictionInvalid =
    !io.prediction.bits.isValid ||
      io.prediction.bits.status =/= StreamStatus.Success
  private val malformed = metadataMismatch || predictionInvalid
  private val operandsAvailable =
    pairValid && (!needsUnpredictable || io.unpredictable.valid)

  io.out.valid := operandsAvailable && !malformed
  io.out.bits.quantIndex := io.index.bits.quantIndex
  io.out.bits.predictedBits := io.prediction.bits.predictedBits
  io.out.bits.unpredictableBits := Mux(
    needsUnpredictable,
    io.unpredictable.bits.value,
    0.U
  )
  io.out.bits.arithmeticExceptionFlags :=
    io.prediction.bits.arithmeticExceptionFlags
  io.out.bits.isValid := true.B
  io.out.bits.status := StreamStatus.Success
  io.out.bits.frameStart := io.index.bits.frameStart
  io.out.bits.frameEnd := io.index.bits.frameEnd

  // Once paired metadata is irreparable, consume the pair immediately rather
  // than deadlocking behind a raw value that cannot make the record legal.
  private val retirePair = Mux(
    malformed,
    pairValid,
    operandsAvailable && io.out.ready
  )
  io.prediction.ready := io.index.valid && retirePair
  io.index.ready := io.prediction.valid && retirePair
  io.unpredictable.ready :=
    pairValid && needsUnpredictable &&
      Mux(malformed, true.B, io.out.ready)

  io.error.valid := pairValid && malformed
  io.error.bits := Mux(
    metadataMismatch,
    StreamStatus.ProtocolViolation,
    Mux(
      io.prediction.bits.status =/= StreamStatus.Success,
      io.prediction.bits.status,
      StreamStatus.MalformedStream
    )
  )
}

object EmitSz3Binary32RecoverySampleJoiner extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32RecoverySampleJoiner,
    Array("--target-dir", "build/sz3_binary32_recovery_sample_joiner")
  )
}
