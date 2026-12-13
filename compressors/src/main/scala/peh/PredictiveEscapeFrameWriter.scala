/*
 * ReMoZ | peh | PredictiveEscapeFrameWriter
 *
 * - Inputs: config (PredictiveEscapeConfig), in (DenseSideAtom).
 * - Outputs: out (DenseSideStoredFrame), error (StreamStatus).
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding.DenseSideSplitter
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameWriter

/**
  * PEH1 adapter over the reusable bounded dense/side frame writer.
  *
  * The adapter separates each atomic mapper result, preserves the error bound
  * and restart interval as opaque storage metadata, and delegates ordering,
  * count, marker, capacity, and padding behavior to generic modules. A child
  * protocol error aborts their current transaction on the following cycle so
  * a fresh configuration can recover without a global reset.
  */
class PredictiveEscapeFrameWriter(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)

  private val metadataBits = PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val maxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits)))
    val in = Flipped(Decoupled(new DenseSideAtom(7, sampleBits)))
    val out = Decoupled(new DenseSideStoredFrame(
      7,
      sampleBits,
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = metadataBits
    ))
    val error = Valid(StreamStatus())
  })

  val abortChildrenReg = RegInit(false.B)
  val frameActiveReg = RegInit(false.B)
  val childReset = reset.asBool || abortChildrenReg
  private val splitter = withReset(childReset) {
    Module(new DenseSideSplitter(7, sampleBits))
  }
  private val writer = withReset(childReset) {
    Module(new DenseSideFrameWriter(
      7,
      sampleBits,
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = metadataBits
    ))
  }

  val configMalformed = io.config.bits.sampleCount === 0.U ||
    io.config.bits.sampleCount > maxFrameSamples.U ||
    io.config.bits.errorBound === 0.U ||
    io.config.bits.errorBound > maxError.U(32.W) ||
    io.config.bits.restartInterval === 0.U ||
    io.config.bits.restartInterval > io.config.bits.sampleCount
  writer.io.cfg.valid := io.config.valid && !configMalformed &&
    !abortChildrenReg && !frameActiveReg
  writer.io.cfg.bits.frameId := io.config.bits.frameId
  writer.io.cfg.bits.denseCount := io.config.bits.sampleCount
  writer.io.cfg.bits.metadata := Cat(
    io.config.bits.restartInterval,
    io.config.bits.errorBound
  )
  io.config.ready := !abortChildrenReg && !frameActiveReg &&
    writer.io.cfg.ready

  splitter.io.in.valid := io.in.valid && !abortChildrenReg && frameActiveReg
  splitter.io.in.bits := io.in.bits
  io.in.ready := !abortChildrenReg && frameActiveReg && splitter.io.in.ready
  writer.io.dense <> splitter.io.dense
  writer.io.side <> splitter.io.side
  io.out <> writer.io.out

  val localConfigError = io.config.fire && configMalformed
  val childError = splitter.io.error.valid || writer.io.error.valid
  io.error.valid := localConfigError || childError
  io.error.bits := Mux(
    localConfigError,
    StreamStatus.UnsupportedConfig,
    Mux(splitter.io.error.valid, splitter.io.error.bits, writer.io.error.bits)
  )

  abortChildrenReg := false.B
  when(io.config.fire && !configMalformed) {
    frameActiveReg := true.B
  }
  when(io.out.fire) {
    frameActiveReg := false.B
  }
  when(childError) {
    abortChildrenReg := true.B
    frameActiveReg := false.B
  }
}

/** Emits the initial UInt16 PEH1 bounded-frame writer adapter. */
object EmitPredictiveEscapeFrameWriterUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFrameWriter(16, signedData = false, 64),
    Array("--target-dir", "build/predictive_escape_frame_writer_u16")
  )
}
