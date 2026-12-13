/*
 * ReMoZ | sz3 | Sz3DenseSideFrameAdapters
 *
 * Thin SZ3 mapping onto the generic dense/side frame writer.
 * - Definitions: Sz3DenseSideFrameWriter, Sz3DenseSideFrameReader,
 *   EmitSz3DenseSideFrameWriter.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._
import modularhwcomp.storage.{DenseSideFrameReader, DenseSideFrameWriter}

/**
  * Thin SZ3 mapping onto the generic dense/side frame writer.
  *
  * Every quantization index becomes one dense symbol. Index zero is translated
  * to the generic `needsSide` bit, and unpredictable values are copied into the
  * ordered side stream. The SZ3 absolute-error bound is preserved only as
  * opaque metadata; the storage implementation does not interpret it.
  */
class Sz3DenseSideFrameWriter(val maxSamples: Int = 64) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3TraversalCodecConfig(maxSamples)))
    val index = Flipped(Decoupled(new Sz3QuantizationIndex))
    val unpredictable = Flipped(Decoupled(new Sz3UnpredictableValue))
    val out = Decoupled(new DenseSideStoredFrame(
      Sz3IntConstants.QuantIndexBits,
      Sz3IntConstants.SampleBits,
      maxSamples,
      maxSamples,
      frameIdBits = 16,
      metadataBits = 32
    ))
    val error = Valid(StreamStatus())
  })

  private val writer = Module(new DenseSideFrameWriter(
    Sz3IntConstants.QuantIndexBits,
    Sz3IntConstants.SampleBits,
    maxSamples,
    maxSamples,
    frameIdBits = 16,
    metadataBits = 32
  ))

  val invalidErrorBound = io.cfg.bits.absErrorBound === 0.U
  writer.io.cfg.valid := io.cfg.valid && !invalidErrorBound
  writer.io.cfg.bits.frameId    := io.cfg.bits.frameId
  writer.io.cfg.bits.denseCount := io.cfg.bits.sampleCount
  writer.io.cfg.bits.metadata   := io.cfg.bits.absErrorBound
  io.cfg.ready := Mux(invalidErrorBound, true.B, writer.io.cfg.ready)
  val localConfigError = io.cfg.fire && invalidErrorBound

  writer.io.dense.valid           := io.index.valid
  writer.io.dense.bits.data       := io.index.bits.quantIndex
  writer.io.dense.bits.needsSide  := io.index.bits.quantIndex === 0.U
  writer.io.dense.bits.frameStart := io.index.bits.frameStart
  writer.io.dense.bits.frameEnd   := io.index.bits.frameEnd
  io.index.ready                  := writer.io.dense.ready

  writer.io.side.valid     := io.unpredictable.valid
  writer.io.side.bits.data := io.unpredictable.bits.value
  io.unpredictable.ready   := writer.io.side.ready

  io.out <> writer.io.out
  io.error.valid := localConfigError || writer.io.error.valid
  io.error.bits := Mux(
    localConfigError,
    StreamStatus.UnsupportedConfig,
    writer.io.error.bits
  )
}

/**
  * Thin validating SZ3 view of the generic dense/side frame reader.
  *
  * Every valid dense entry must agree that `needsSide` is exactly equivalent
  * to `quantIndex == 0`. The default path validates before generic acceptance.
  * The optional registered-prevalidation path eagerly captures the record and
  * its semantic result, reports a mismatch in the original acceptance cycle,
  * and only releases a valid registered record to the generic eager reader.
  * Neither path can expose partial output from a malformed record.
  */
class Sz3DenseSideFrameReader(
    val maxSamples: Int = 64,
    val useRegisteredPrevalidationCapture: Boolean = false
) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new DenseSideStoredFrame(
      Sz3IntConstants.QuantIndexBits,
      Sz3IntConstants.SampleBits,
      maxSamples,
      maxSamples,
      frameIdBits = 16,
      metadataBits = 32
    )))
    val metadata = Decoupled(new Sz3DenseSideFrameMetadata(maxSamples))
    val index = Decoupled(new Sz3QuantizationIndex)
    val unpredictable = Decoupled(new Sz3UnpredictableValue)
    val error = Valid(StreamStatus())
  })

  private val reader = Module(new DenseSideFrameReader(
    Sz3IntConstants.QuantIndexBits,
    Sz3IntConstants.SampleBits,
    maxSamples,
    maxSamples,
    frameIdBits = 16,
    metadataBits = 32,
    captureBeforeValidation = useRegisteredPrevalidationCapture
  ))

  val semanticMismatch = io.in.bits.metadata === 0.U ||
    (0 until maxSamples).map { i =>
      i.U < io.in.bits.denseCount &&
      (io.in.bits.denseNeedsSide(i) =/=
        (io.in.bits.denseData(i) === 0.U))
    }.reduce(_ || _)

  val semanticError = WireDefault(false.B)
  if (useRegisteredPrevalidationCapture) {
    // Capture is unconditional; the wide semantic predicate only drives the
    // pending bit and error pulse, not the generic reader's fire/control cone.
    val prevalidationFrameReg = Reg(new DenseSideStoredFrame(
      Sz3IntConstants.QuantIndexBits,
      Sz3IntConstants.SampleBits,
      maxSamples,
      maxSamples,
      frameIdBits = 16,
      metadataBits = 32
    ))
    val prevalidationPendingReg = RegInit(false.B)

    io.in.ready := !prevalidationPendingReg && reader.io.in.ready
    reader.io.in.valid := prevalidationPendingReg
    reader.io.in.bits := prevalidationFrameReg
    semanticError := io.in.fire && semanticMismatch

    when(io.in.fire) {
      prevalidationFrameReg := io.in.bits
      prevalidationPendingReg := !semanticMismatch
    }
    when(reader.io.in.fire) {
      prevalidationPendingReg := false.B
    }
  } else {
    reader.io.in.valid := io.in.valid && !semanticMismatch
    reader.io.in.bits  := io.in.bits
    io.in.ready := Mux(semanticMismatch, true.B, reader.io.in.ready)
    semanticError := io.in.fire && semanticMismatch
  }

  io.metadata.valid := reader.io.metadata.valid
  io.metadata.bits.codecConfig.frameId := reader.io.metadata.bits.frameId
  io.metadata.bits.codecConfig.sampleCount :=
    reader.io.metadata.bits.denseCount
  io.metadata.bits.codecConfig.absErrorBound :=
    reader.io.metadata.bits.metadata
  io.metadata.bits.unpredictableCount :=
    reader.io.metadata.bits.sideCount
  reader.io.metadata.ready := io.metadata.ready

  io.index.valid           := reader.io.dense.valid
  io.index.bits.quantIndex := reader.io.dense.bits.data
  io.index.bits.frameStart := reader.io.dense.bits.frameStart
  io.index.bits.frameEnd   := reader.io.dense.bits.frameEnd
  reader.io.dense.ready    := io.index.ready

  io.unpredictable.valid      := reader.io.side.valid
  io.unpredictable.bits.value := reader.io.side.bits.data
  reader.io.side.ready        := io.unpredictable.ready

  io.error.valid := semanticError || reader.io.error.valid
  io.error.bits := Mux(
    semanticError,
    StreamStatus.ProtocolViolation,
    reader.io.error.bits
  )
}

/** Emits the SZ3-to-generic dense/side storage writer adapter. */
object EmitSz3DenseSideFrameWriter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3DenseSideFrameWriter(64),
    Array("--target-dir", "build/sz3_dense_side_frame_writer")
  )
}

/** Emits the generic-storage-to-SZ3 reader adapter. */
object EmitSz3DenseSideFrameReader extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3DenseSideFrameReader(64),
    Array("--target-dir", "build/sz3_dense_side_frame_reader")
  )
}

/** Emits the registered-prevalidation family reader timing candidate. */
object EmitSz3DenseSideFrameReaderRegisteredPrevalidation extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3DenseSideFrameReader(
      64,
      useRegisteredPrevalidationCapture = true
    ),
    Array(
      "--target-dir",
      "build/sz3_dense_side_frame_reader_registered_prevalidation"
    )
  )
}
