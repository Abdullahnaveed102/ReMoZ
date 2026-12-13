/*
 * ReMoZ | mgard | MgardFp32BatchedZstdCodec4096
 *
 * Production MGARD profile that batches 64 numerical units into one Zstd frame.
 * - Definitions: MgardFp32BatchedZstdCompressor4096,
 *   MgardFp32BatchedZstdDecompressor4096, EmitMgardFp32BatchedZstdCompressor4096.
 */

package modularhwcomp.pipelines.mgard

import chisel3._
import chisel3.util._
import modularhwcomp.families.mgard.MgardFp32LinfQuantum64Request
import modularhwcomp.formats.zstd.{
  AmdZstdCompressedFrameDecoder,
  AmdZstdCompressedFrameEncoder
}
import modularhwcomp.protocol.{ByteBeat, SampleBeat, StreamStatus}

/**
  * Production MGARD profile that batches 64 numerical units into one Zstd frame.
  *
  * The reusable, reference-matched 64-sample MGARD core remains unchanged.
  * This controller applies one tolerance to 64 consecutive units, removes the
  * internal unit markers from their canonical 512-byte signed-index streams,
  * and presents exactly one 32 KiB frame to the AMD backend. Besides improving
  * compression context, the batching avoids a retained AMD small-frame
  * interoperability corner without detecting or rewriting compressed bytes.
  */
class MgardFp32BatchedZstdCompressor4096 extends Module {
  private val Blocks = 64
  private val SamplesPerBlock = 64

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val busy = Output(Bool())
    val error = Valid(StreamStatus())
  })

  private val abortReg = RegInit(false.B)
  abortReg := false.B
  private val childReset = reset.asBool || abortReg
  private val raw = withReset(childReset) {
    Module(new MgardFp32RawIndexCompressor64)
  }
  private val backend = withReset(childReset) {
    Module(new AmdZstdCompressedFrameEncoder)
  }

  private val sIdle :: sIssueBlock :: sInputBlock :: sDrainBlock :: sWaitBackend :: Nil =
    Enum(5)
  private val stateReg = RegInit(sIdle)
  private val cfgReg = Reg(new MgardFp32LinfQuantum64Request)
  private val blockReg = RegInit(0.U(log2Ceil(Blocks).W))
  private val sampleReg = RegInit(0.U(log2Ceil(SamplesPerBlock).W))
  private val localErrorReg = RegInit(false.B)
  localErrorReg := false.B

  io.cfg.ready := stateReg === sIdle
  when(io.cfg.fire) {
    cfgReg := io.cfg.bits
    blockReg := 0.U
    sampleReg := 0.U
    stateReg := sIssueBlock
  }

  raw.io.cfg.valid := stateReg === sIssueBlock
  raw.io.cfg.bits := cfgReg
  when(raw.io.cfg.fire) {
    sampleReg := 0.U
    stateReg := sInputBlock
  }

  private val globalStart = blockReg === 0.U && sampleReg === 0.U
  private val globalEnd =
    blockReg === (Blocks - 1).U && sampleReg === (SamplesPerBlock - 1).U
  private val inputMalformed =
    io.in.bits.nSamples =/= 1.U ||
      io.in.bits.frameStart =/= globalStart ||
      io.in.bits.frameEnd =/= globalEnd
  io.in.ready := stateReg === sInputBlock &&
    Mux(inputMalformed, true.B, raw.io.in.ready)
  raw.io.in.valid := stateReg === sInputBlock && io.in.valid && !inputMalformed
  raw.io.in.bits.samples := io.in.bits.samples
  raw.io.in.bits.nSamples := 1.U
  raw.io.in.bits.frameStart := sampleReg === 0.U
  raw.io.in.bits.frameEnd := sampleReg === (SamplesPerBlock - 1).U

  when(stateReg === sInputBlock && io.in.valid && inputMalformed) {
    localErrorReg := true.B
    abortReg := true.B
    stateReg := sIdle
  }.elsewhen(raw.io.in.fire) {
    when(sampleReg === (SamplesPerBlock - 1).U) {
      sampleReg := 0.U
      stateReg := sDrainBlock
    }.otherwise {
      sampleReg := sampleReg + 1.U
    }
  }

  backend.io.in.valid := raw.io.out.valid
  backend.io.in.bits.data := raw.io.out.bits.data
  backend.io.in.bits.nBytes := raw.io.out.bits.nBytes
  backend.io.in.bits.frameStart := raw.io.out.bits.frameStart && blockReg === 0.U
  backend.io.in.bits.frameEnd :=
    raw.io.out.bits.frameEnd && blockReg === (Blocks - 1).U
  raw.io.out.ready := backend.io.in.ready
  io.out <> backend.io.out

  when(raw.io.out.fire && raw.io.out.bits.frameEnd) {
    when(blockReg === (Blocks - 1).U) {
      stateReg := sWaitBackend
    }.otherwise {
      blockReg := blockReg + 1.U
      stateReg := sIssueBlock
    }
  }
  when(stateReg === sWaitBackend && !backend.io.busy) {
    stateReg := sIdle
  }

  private val childError = raw.io.error.valid || backend.io.error.valid
  io.error.valid := localErrorReg || childError
  io.error.bits := Mux(localErrorReg, StreamStatus.ProtocolViolation,
    Mux(backend.io.error.valid, backend.io.error.bits, raw.io.error.bits))
  when(childError) {
    abortReg := true.B
    stateReg := sIdle
  }
  io.busy := stateReg =/= sIdle || backend.io.busy
}

/** Reciprocal 4,096-sample inverse with 512-byte unit retagging. */
class MgardFp32BatchedZstdDecompressor4096 extends Module {
  private val Blocks = 64
  private val BytesPerBlock = 512

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val busy = Output(Bool())
    val error = Valid(StreamStatus())
  })

  private val abortReg = RegInit(false.B)
  abortReg := false.B
  private val childReset = reset.asBool || abortReg
  private val backend = withReset(childReset) {
    Module(new AmdZstdCompressedFrameDecoder)
  }
  private val raw = withReset(childReset) {
    Module(new MgardFp32RawIndexDecompressor64)
  }

  private val sIdle :: sIssueBlock :: sDecodeBlock :: sDrainBlock :: sWaitBackend :: Nil =
    Enum(5)
  private val stateReg = RegInit(sIdle)
  private val cfgReg = Reg(new MgardFp32LinfQuantum64Request)
  private val blockReg = RegInit(0.U(log2Ceil(Blocks).W))
  private val byteReg = RegInit(0.U(log2Ceil(BytesPerBlock).W))

  io.cfg.ready := stateReg === sIdle
  when(io.cfg.fire) {
    cfgReg := io.cfg.bits
    blockReg := 0.U
    byteReg := 0.U
    stateReg := sIssueBlock
  }
  raw.io.cfg.valid := stateReg === sIssueBlock
  raw.io.cfg.bits := cfgReg
  when(raw.io.cfg.fire) {
    byteReg := 0.U
    stateReg := sDecodeBlock
  }

  backend.io.in.valid := io.in.valid && stateReg =/= sIdle
  backend.io.in.bits := io.in.bits
  io.in.ready := stateReg =/= sIdle && backend.io.in.ready

  raw.io.in.valid := stateReg === sDecodeBlock && backend.io.out.valid
  raw.io.in.bits.data := backend.io.out.bits.data
  raw.io.in.bits.nBytes := backend.io.out.bits.nBytes
  raw.io.in.bits.frameStart := byteReg === 0.U
  raw.io.in.bits.frameEnd := byteReg === (BytesPerBlock - 1).U
  backend.io.out.ready := stateReg === sDecodeBlock && raw.io.in.ready

  when(raw.io.in.fire) {
    when(byteReg === (BytesPerBlock - 1).U) {
      byteReg := 0.U
      stateReg := sDrainBlock
    }.otherwise {
      byteReg := byteReg + 1.U
    }
  }

  io.out.valid := raw.io.out.valid
  io.out.bits.samples := raw.io.out.bits.samples
  io.out.bits.nSamples := raw.io.out.bits.nSamples
  io.out.bits.frameStart := raw.io.out.bits.frameStart && blockReg === 0.U
  io.out.bits.frameEnd :=
    raw.io.out.bits.frameEnd && blockReg === (Blocks - 1).U
  raw.io.out.ready := io.out.ready

  when(raw.io.out.fire && raw.io.out.bits.frameEnd) {
    when(blockReg === (Blocks - 1).U) {
      stateReg := sWaitBackend
    }.otherwise {
      blockReg := blockReg + 1.U
      stateReg := sIssueBlock
    }
  }
  when(stateReg === sWaitBackend && !backend.io.busy) {
    stateReg := sIdle
  }

  private val childError = backend.io.error.valid || raw.io.error.valid
  io.error.valid := childError
  io.error.bits := Mux(
    raw.io.error.valid, raw.io.error.bits, backend.io.error.bits)
  when(childError) {
    abortReg := true.B
    stateReg := sIdle
  }
  io.busy := stateReg =/= sIdle || backend.io.busy
}

object EmitMgardFp32BatchedZstdCompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32BatchedZstdCompressor4096,
    Array("--target-dir", "build/mgard_fp32_batched_zstd_compressor4096"))
}

object EmitMgardFp32BatchedZstdDecompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32BatchedZstdDecompressor4096,
    Array("--target-dir", "build/mgard_fp32_batched_zstd_decompressor4096"))
}
