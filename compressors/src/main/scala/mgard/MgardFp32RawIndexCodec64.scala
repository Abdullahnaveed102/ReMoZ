/*
 * ReMoZ | mgard | MgardFp32RawIndexCodec64
 *
 * MGARD FP32 profile through its canonical raw signed-index byte boundary.
 * - Definitions: MgardFp32RawIndexCompressor64, MgardFp32RawIndexDecompressor64,
 *   EmitMgardFp32RawIndexCompressor64.
 */

package modularhwcomp.pipelines.mgard

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  FramedCodeToSampleAdapter,
  FramedSampleToCodeAdapter,
  ScalarFormatLittleEndianParser,
  ScalarFormatLittleEndianSerializer
}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.families.mgard.MgardFp32LinfQuantum64Request
import modularhwcomp.protocol.{ByteBeat, SampleBeat, StreamStatus}

/**
  * MGARD FP32 profile through its canonical raw signed-index byte boundary.
  *
  * The reference-matched transform/quantizer emits 64 signed-int64 indices.
  * Generic envelope and scalar-transport adapters then serialize every stored
  * bit in little-endian order. This raw 512-byte frame is independently useful
  * for verification and is the exact input expected by a selectable lossless
  * backend such as the qualified compressed-Zstd implementation.
  */
class MgardFp32RawIndexCompressor64 extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  private val abortReg = RegInit(false.B)
  abortReg := false.B
  private val localReset = reset.asBool || abortReg
  private val front = withReset(localReset) {
    Module(new MgardFp32FrontEndCompressor64)
  }
  private val envelope = withReset(localReset) {
    Module(new FramedCodeToSampleAdapter(64))
  }
  private val serializer = withReset(localReset) {
    Module(new ScalarFormatLittleEndianSerializer(ScalarFormat.SInt(64)))
  }

  front.io.cfg <> io.cfg
  front.io.in <> io.in
  envelope.io.in <> front.io.out
  serializer.io.in <> envelope.io.out
  io.out <> serializer.io.out

  private val anyError = front.io.error.valid || envelope.io.error.valid ||
    serializer.io.error.valid
  io.error.valid := anyError
  io.error.bits := Mux(
    serializer.io.error.valid, serializer.io.error.bits,
    Mux(envelope.io.error.valid, envelope.io.error.bits, front.io.error.bits))
  when(anyError) {
    abortReg := true.B
  }
}

/** Exact reciprocal of the MGARD raw signed-index byte boundary. */
class MgardFp32RawIndexDecompressor64 extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val abortReg = RegInit(false.B)
  abortReg := false.B
  private val localReset = reset.asBool || abortReg
  private val parser = withReset(localReset) {
    Module(new ScalarFormatLittleEndianParser(ScalarFormat.SInt(64)))
  }
  private val envelope = withReset(localReset) {
    Module(new FramedSampleToCodeAdapter(64))
  }
  private val front = withReset(localReset) {
    Module(new MgardFp32FrontEndDecompressor64)
  }

  front.io.cfg <> io.cfg
  parser.io.in <> io.in
  envelope.io.in <> parser.io.out
  front.io.in <> envelope.io.out
  io.out <> front.io.out

  private val anyError = parser.io.error.valid || envelope.io.error.valid ||
    front.io.error.valid
  io.error.valid := anyError
  io.error.bits := Mux(
    front.io.error.valid, front.io.error.bits,
    Mux(envelope.io.error.valid, envelope.io.error.bits, parser.io.error.bits))
  when(anyError) {
    abortReg := true.B
  }
}

object EmitMgardFp32RawIndexCompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32RawIndexCompressor64,
    Array("--target-dir", "build/mgard_fp32_raw_index_compressor64"))
}

object EmitMgardFp32RawIndexDecompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32RawIndexDecompressor64,
    Array("--target-dir", "build/mgard_fp32_raw_index_decompressor64"))
}
