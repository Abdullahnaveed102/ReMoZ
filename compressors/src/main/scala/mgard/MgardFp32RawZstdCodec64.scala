/*
 * ReMoZ | mgard | MgardFp32RawZstdCodec64
 *
 * Correctness-first MGARD profile using the reusable RFC 8878 raw-frame path.
 * - Definitions: MgardFp32RawZstdCompressor64, MgardFp32RawZstdDecompressor64,
 *   EmitMgardFp32RawZstdCompressor64.
 */

package modularhwcomp.pipelines.mgard

import chisel3._
import chisel3.util._
import modularhwcomp.families.mgard.MgardFp32LinfQuantum64Request
import modularhwcomp.formats.zstd.{ZstdRawFrameDecoder, ZstdRawFrameEncoder}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol.{ByteBeat, SampleBeat, StreamStatus}

/**
  * Correctness-first MGARD profile using the reusable RFC 8878 raw-frame path.
  *
  * The numerical algorithm and canonical 64 x SInt64 index payload are exactly
  * the same as [[MgardFp32RawIndexCompressor64]]. The fixed 512-byte payload is
  * wrapped in one legal single-segment Zstandard raw block, producing exactly
  * 528 bytes. This profile exists because the pinned AMD compressed backend
  * has a retained sparse-content interoperability defect; it deliberately
  * makes no compression-ratio claim for the lossless backend.
  */
class MgardFp32RawZstdCompressor64 extends Module {
  private val RawBytes = 512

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
    Module(new ZstdRawFrameEncoder(RawBytes))
  }
  private val boundary = withReset(localReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 2, isolateReady = true))
  }

  // Atomic ready/valid fork: neither child may consume the transaction alone.
  raw.io.cfg.valid := io.cfg.valid && backend.io.cfg.ready
  raw.io.cfg.bits := io.cfg.bits
  backend.io.cfg.valid := io.cfg.valid && raw.io.cfg.ready
  backend.io.cfg.bits.frameId := 0.U
  backend.io.cfg.bits.byteCount := RawBytes.U
  io.cfg.ready := raw.io.cfg.ready && backend.io.cfg.ready

  raw.io.in <> io.in
  boundary.io.in <> raw.io.out
  backend.io.in <> boundary.io.out
  backend.io.descriptor.ready := true.B
  io.out <> backend.io.out
  io.busy := !io.cfg.ready || boundary.io.out.valid || backend.io.out.valid

  private val anyError = raw.io.error.valid || backend.io.error.valid
  io.error.valid := anyError
  io.error.bits := Mux(
    backend.io.error.valid, backend.io.error.bits, raw.io.error.bits)
  when(anyError) { abortReg := true.B }
}

/** Exact reciprocal of [[MgardFp32RawZstdCompressor64]]. */
class MgardFp32RawZstdDecompressor64 extends Module {
  private val RawBytes = 512
  private val FrameBytes = 528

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
    Module(new ZstdRawFrameDecoder(RawBytes))
  }
  private val raw = withReset(localReset) {
    Module(new MgardFp32RawIndexDecompressor64)
  }
  private val boundary = withReset(localReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 2, isolateReady = true))
  }

  backend.io.cfg.valid := io.cfg.valid && raw.io.cfg.ready
  backend.io.cfg.bits.frameId := 0.U
  backend.io.cfg.bits.expectedByteCount := RawBytes.U
  backend.io.cfg.bits.frameByteCount := FrameBytes.U
  raw.io.cfg.valid := io.cfg.valid && backend.io.cfg.ready
  raw.io.cfg.bits := io.cfg.bits
  io.cfg.ready := backend.io.cfg.ready && raw.io.cfg.ready

  backend.io.in <> io.in
  backend.io.descriptor.ready := true.B
  boundary.io.in <> backend.io.out
  raw.io.in <> boundary.io.out
  io.out <> raw.io.out
  io.busy := !io.cfg.ready || boundary.io.out.valid || raw.io.out.valid

  private val anyError = backend.io.error.valid || raw.io.error.valid
  io.error.valid := anyError
  io.error.bits := Mux(
    raw.io.error.valid, raw.io.error.bits, backend.io.error.bits)
  when(anyError) { abortReg := true.B }
}

object EmitMgardFp32RawZstdCompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32RawZstdCompressor64,
    Array("--target-dir", "build/mgard_fp32_raw_zstd_compressor64"))
}

object EmitMgardFp32RawZstdDecompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32RawZstdDecompressor64,
    Array("--target-dir", "build/mgard_fp32_raw_zstd_decompressor64"))
}
