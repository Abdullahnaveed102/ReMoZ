/*
 * ReMoZ | mgard | MgardFp32FrontEndCodec64
 *
 * Complete MGARD 1.6.0 FP32 transform/quantization front end.
 * - Definitions: MgardFp32FrontEndCompressor64, MgardFp32FrontEndDecompressor64,
 *   EmitMgardFp32FrontEndCompressor64.
 */

package modularhwcomp.pipelines.mgard

import chisel3._
import chisel3.util.{Decoupled, Valid}
import modularhwcomp.families.mgard._
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol.{CodeBeat, SampleBeat, StreamStatus}

/**
  * Complete MGARD 1.6.0 FP32 transform/quantization front end.
  *
  * Natural-order samples are permuted into MGARD hierarchy order, decomposed
  * across all six levels, and quantized with the runtime absolute L-infinity
  * tolerance. The output is the exact signed-int64 sequence consumed by the
  * independently selectable lossless payload backend.
  */
class MgardFp32FrontEndCompressor64 extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new CodeBeat(1, 64))
    val error = Valid(StreamStatus())
  })

  private val abortReg = RegInit(false.B)
  abortReg := false.B
  private val pipelineReset = reset.asBool || abortReg
  private val shuffle = withReset(pipelineReset) {
    Module(new MgardFp32HierarchyShuffle64)
  }
  private val transform = withReset(pipelineReset) {
    Module(new MgardFp32Decompose64)
  }
  private val shuffleBoundary = withReset(pipelineReset) {
    Module(new ElasticBuffer(
      new SampleBeat(1, 32), entries = 2, isolateReady = true))
  }
  private val quantizer = withReset(pipelineReset) {
    Module(new MgardFp32CoefficientQuantizer64)
  }
  private val transformBoundary = withReset(pipelineReset) {
    Module(new ElasticBuffer(
      new SampleBeat(1, 32), entries = 2, isolateReady = true))
  }
  private val activeReg = RegInit(false.B)

  io.cfg.ready := !activeReg && quantizer.io.cfg.ready
  quantizer.io.cfg.valid := !activeReg && io.cfg.valid
  quantizer.io.cfg.bits := io.cfg.bits

  io.in.ready := activeReg && shuffle.io.in.ready
  shuffle.io.in.valid := activeReg && io.in.valid
  shuffle.io.in.bits := io.in.bits
  shuffleBoundary.io.in <> shuffle.io.out
  transform.io.in <> shuffleBoundary.io.out
  transformBoundary.io.in <> transform.io.out
  quantizer.io.in <> transformBoundary.io.out
  io.out.valid := activeReg && quantizer.io.out.valid
  io.out.bits := quantizer.io.out.bits
  quantizer.io.out.ready := activeReg && io.out.ready

  private val anyError =
    shuffle.io.error.valid || transform.io.error.valid ||
      quantizer.io.error.valid
  io.error.valid := anyError
  io.error.bits := Mux(
    quantizer.io.error.valid, quantizer.io.error.bits,
    Mux(transform.io.error.valid, transform.io.error.bits,
      shuffle.io.error.bits))

  when(io.cfg.fire) {
    activeReg := true.B
  }
  when(anyError) {
    activeReg := false.B
    abortReg := true.B
  }
  when(io.out.fire && io.out.bits.frameEnd) {
    activeReg := false.B
  }
}

/**
  * Exact reciprocal MGARD front end.
  *
  * Signed indices are dequantized with the same tolerance, recomposed through
  * all hierarchy levels, and permuted back to natural sample order.
  */
class MgardFp32FrontEndDecompressor64 extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val in = Flipped(Decoupled(new CodeBeat(1, 64)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val abortReg = RegInit(false.B)
  abortReg := false.B
  private val pipelineReset = reset.asBool || abortReg
  private val dequantizer = withReset(pipelineReset) {
    Module(new MgardFp32CoefficientDequantizer64)
  }
  private val transform = withReset(pipelineReset) {
    Module(new MgardFp32Recompose64)
  }
  private val transformBoundary = withReset(pipelineReset) {
    Module(new ElasticBuffer(
      new SampleBeat(1, 32), entries = 2, isolateReady = true))
  }
  private val unshuffleBoundary = withReset(pipelineReset) {
    Module(new ElasticBuffer(
      new SampleBeat(1, 32), entries = 2, isolateReady = true))
  }
  private val unshuffle = withReset(pipelineReset) {
    Module(new MgardFp32HierarchyUnshuffle64)
  }
  private val activeReg = RegInit(false.B)

  io.cfg.ready := !activeReg && dequantizer.io.cfg.ready
  dequantizer.io.cfg.valid := !activeReg && io.cfg.valid
  dequantizer.io.cfg.bits := io.cfg.bits

  io.in.ready := activeReg && dequantizer.io.in.ready
  dequantizer.io.in.valid := activeReg && io.in.valid
  dequantizer.io.in.bits := io.in.bits
  transformBoundary.io.in <> dequantizer.io.out
  transform.io.in <> transformBoundary.io.out
  unshuffleBoundary.io.in <> transform.io.out
  unshuffle.io.in <> unshuffleBoundary.io.out
  io.out.valid := activeReg && unshuffle.io.out.valid
  io.out.bits := unshuffle.io.out.bits
  unshuffle.io.out.ready := activeReg && io.out.ready

  private val anyError =
    dequantizer.io.error.valid || transform.io.error.valid ||
      unshuffle.io.error.valid
  io.error.valid := anyError
  io.error.bits := Mux(
    unshuffle.io.error.valid, unshuffle.io.error.bits,
    Mux(transform.io.error.valid, transform.io.error.bits,
      dequantizer.io.error.bits))

  when(io.cfg.fire) {
    activeReg := true.B
  }
  when(anyError) {
    activeReg := false.B
    abortReg := true.B
  }
  when(io.out.fire && io.out.bits.frameEnd) {
    activeReg := false.B
  }
}

object EmitMgardFp32FrontEndCompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32FrontEndCompressor64,
    Array("--target-dir", "build/mgard_fp32_front_end_compressor64"))
}

object EmitMgardFp32FrontEndDecompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32FrontEndDecompressor64,
    Array("--target-dir", "build/mgard_fp32_front_end_decompressor64"))
}
