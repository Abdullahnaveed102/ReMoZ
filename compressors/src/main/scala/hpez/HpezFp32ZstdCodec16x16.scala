/*
 * ReMoZ | hpez | HpezFp32ZstdCodec16x16
 *
 * Complete HPEZ Q2 FP32 project profile with its AMD Zstd backend.
 * - Definitions: HpezFp32ZstdCompressor16x16, HpezFp32ZstdDecompressor16x16,
 *   EmitHpezFp32ZstdCompressor16x16.
 */

package modularhwcomp.pipelines.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.families.hpez.{
  HpezFp32FrontEndConfig16x16,
  HpezFp32ProjectContainerBuilder16x16,
  HpezFp32ProjectContainerDecoder16x16
}
import modularhwcomp.formats.zstd.{
  AmdZstdCompressedFrameDecoder,
  AmdZstdCompressedFrameEncoder
}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol.{ByteBeat, SampleBeat, StreamStatus}

/**
  * Complete HPEZ Q2 FP32 project profile with its AMD Zstd backend.
  *
  * The family front end is algorithm- and reconstruction-matched to QoZ Q2.
  * Its compact Huffman tree, encoded indices, raw escapes, and four level
  * bounds are wrapped in the strict self-contained HPZ1 container before the
  * already qualified RFC 8878 backend. The project container is intentionally
  * not advertised as byte-compatible with the upstream QoZ file format.
  */
class HpezFp32ZstdCompressor16x16 extends Module {
  val io = IO(new Bundle {
    val config = Flipped(Decoupled(new HpezFp32FrontEndConfig16x16))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortReg = RegInit(false.B)
  abortReg := false.B
  private val childReset = reset.asBool || abortReg
  private val hpez = withReset(childReset) {
    Module(new HpezFp32ProjectContainerBuilder16x16)
  }
  private val zstd = withReset(childReset) {
    Module(new AmdZstdCompressedFrameEncoder)
  }
  // A native byte-stream boundary preserves the HPZ1 container exactly while
  // isolating the family front end from the independently qualified backend.
  private val backendBoundary = withReset(childReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 2, isolateReady = true))
  }

  hpez.io.config <> io.config
  hpez.io.in <> io.in
  backendBoundary.io.in <> hpez.io.out
  zstd.io.in <> backendBoundary.io.out
  io.out <> zstd.io.out

  private val childError = hpez.io.error.valid || zstd.io.error.valid
  io.error.valid := childError
  io.error.bits := Mux(
    zstd.io.error.valid, zstd.io.error.bits, hpez.io.error.bits)
  abortReg := childError
  io.busy := hpez.io.busy || backendBoundary.io.out.valid ||
    zstd.io.busy || abortReg
}

/** Reciprocal HPEZ Q2 FP32 project profile through RFC 8878 decompression. */
class HpezFp32ZstdDecompressor16x16 extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortReg = RegInit(false.B)
  abortReg := false.B
  private val childReset = reset.asBool || abortReg
  private val zstd = withReset(childReset) {
    Module(new AmdZstdCompressedFrameDecoder)
  }
  private val hpez = withReset(childReset) {
    Module(new HpezFp32ProjectContainerDecoder16x16)
  }
  // The reciprocal native boundary prevents Zstd backpressure from extending
  // through the complete HPZ1 parser/reconstruction datapath.
  private val backendBoundary = withReset(childReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 2, isolateReady = true))
  }

  zstd.io.in <> io.in
  backendBoundary.io.in <> zstd.io.out
  hpez.io.in <> backendBoundary.io.out
  io.out <> hpez.io.out

  private val childError = zstd.io.error.valid || hpez.io.error.valid
  io.error.valid := childError
  io.error.bits := Mux(
    hpez.io.error.valid, hpez.io.error.bits, zstd.io.error.bits)
  abortReg := childError
  io.busy := zstd.io.busy || backendBoundary.io.out.valid ||
    hpez.io.busy || abortReg
}

object EmitHpezFp32ZstdCompressor16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32ZstdCompressor16x16,
    Array("--target-dir", "build/hpez_fp32_zstd_compressor16x16"))
}

object EmitHpezFp32ZstdDecompressor16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32ZstdDecompressor16x16,
    Array("--target-dir", "build/hpez_fp32_zstd_decompressor16x16"))
}
