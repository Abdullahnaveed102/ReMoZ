/*
 * ReMoZ | mgard | MgardFp32ZstdCodec64
 *
 * Complete MGARD FP32 profile with the retained compressed-Zstd backend.
 * - Definitions: MgardFp32ZstdCompressor64, MgardFp32ZstdDecompressor64,
 *   EmitMgardFp32ZstdCompressor64.
 */

package modularhwcomp.pipelines.mgard

import chisel3._
import chisel3.util._
import modularhwcomp.families.mgard.MgardFp32LinfQuantum64Request
import modularhwcomp.formats.zstd.{
  AmdZstdCompressedFrameDecoder,
  AmdZstdCompressedFrameEncoder
}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol.{ByteBeat, SampleBeat, StreamStatus}

/**
  * Complete MGARD FP32 profile with the retained compressed-Zstd backend.
  *
  * The MGARD front end is reference-matched through its signed coefficient
  * indices. Its canonical 512-byte raw-index frame feeds the independently
  * qualified AMD RFC 8878 encoder. The publication route uses the scheduling-
  * only `EncoderHuffmanIi4Project`; it changes one HLS recurrence II without
  * changing executable statements or bytes. A child error resets the complete
  * graph so no later transaction inherits partial transform or backend state.
  * Integrators must include that retained HLS Verilog source set when
  * compiling this top.
  */
class MgardFp32ZstdCompressor64 extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val busy = Output(Bool())
    val error = Valid(StreamStatus())
  })

  private val abortReg = RegInit(false.B)
  abortReg := false.B
  private val localReset = reset.asBool || abortReg
  private val raw = withReset(localReset) {
    Module(new MgardFp32RawIndexCompressor64)
  }
  private val backend = withReset(localReset) {
    Module(new AmdZstdCompressedFrameEncoder)
  }
  private val backendBoundary = withReset(localReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 2, isolateReady = true))
  }

  raw.io.cfg <> io.cfg
  raw.io.in <> io.in
  backendBoundary.io.in <> raw.io.out
  backend.io.in <> backendBoundary.io.out
  io.out <> backend.io.out
  io.busy := backend.io.busy || backendBoundary.io.out.valid ||
    !raw.io.cfg.ready

  private val anyError = raw.io.error.valid || backend.io.error.valid
  io.error.valid := anyError
  io.error.bits := Mux(
    backend.io.error.valid, backend.io.error.bits, raw.io.error.bits)
  when(anyError) {
    abortReg := true.B
  }
}

/** Reciprocal compressed-Zstd boundary for the complete MGARD FP32 profile. */
class MgardFp32ZstdDecompressor64 extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val busy = Output(Bool())
    val error = Valid(StreamStatus())
  })

  private val abortReg = RegInit(false.B)
  abortReg := false.B
  private val localReset = reset.asBool || abortReg
  private val backend = withReset(localReset) {
    Module(new AmdZstdCompressedFrameDecoder)
  }
  private val raw = withReset(localReset) {
    Module(new MgardFp32RawIndexDecompressor64)
  }
  private val backendBoundary = withReset(localReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 2, isolateReady = true))
  }

  raw.io.cfg <> io.cfg
  backend.io.in <> io.in
  backendBoundary.io.in <> backend.io.out
  raw.io.in <> backendBoundary.io.out
  io.out <> raw.io.out
  io.busy := backend.io.busy || backendBoundary.io.out.valid ||
    !raw.io.cfg.ready

  private val anyError = backend.io.error.valid || raw.io.error.valid
  io.error.valid := anyError
  io.error.bits := Mux(
    raw.io.error.valid, raw.io.error.bits, backend.io.error.bits)
  when(anyError) {
    abortReg := true.B
  }
}

object EmitMgardFp32ZstdCompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32ZstdCompressor64,
    Array("--target-dir", "build/mgard_fp32_zstd_compressor64"))
}

object EmitMgardFp32ZstdDecompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32ZstdDecompressor64,
    Array("--target-dir", "build/mgard_fp32_zstd_decompressor64"))
}
