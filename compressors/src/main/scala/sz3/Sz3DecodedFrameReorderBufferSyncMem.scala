/*
 * ReMoZ | sz3 | Sz3DecodedFrameReorderBufferSyncMem
 *
 * - Inputs: cfg (Sz3InterpolationConfig), commit (Sz3ReconstructedWrite).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Synchronous-memory implementation of the SZ3 decoded-frame reorder store.
  *
  * This module preserves the public contract of
  * [[Sz3DecodedFrameReorderBuffer]] while replacing its asynchronously-read
  * value register array with a `SyncReadMem`. The explicit request/capture
  * schedule makes the storage eligible for FPGA block-memory inference and
  * removes the large dynamic read mux from the output path. The tradeoff is an
  * extra read cycle between ordered output samples; the baseline remains
  * available when minimum small-frame latency is more important than storage
  * scaling.
  *
  * Validity stays in a small register vector so duplicate commits can still be
  * rejected in the commit cycle. A later epoch-tag variant can remove the
  * one-cycle full-vector clear without changing this interface.
  */
class Sz3DecodedFrameReorderBufferSyncMem(val maxSamples: Int = 64)
    extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096)

  private val countBits   = log2Ceil(maxSamples + 1)
  private val addressBits = log2Ceil(maxSamples)

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new Sz3InterpolationConfig(maxSamples)))
    val commit = Flipped(Decoupled(new Sz3ReconstructedWrite(maxSamples)))
    val out    = Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
    val error  = Valid(StreamStatus())
  })

  val values = SyncReadMem(maxSamples, UInt(Sz3IntConstants.SampleBits.W))
  val valid  = RegInit(VecInit(Seq.fill(maxSamples)(false.B)))

  val activeReg      = RegInit(false.B)
  val drainingReg    = RegInit(false.B)
  val frameIdReg     = RegInit(0.U(16.W))
  val sampleCountReg = RegInit(1.U(countBits.W))
  val commitCountReg = RegInit(0.U(countBits.W))
  val drainIndexReg  = RegInit(0.U(countBits.W))

  val readPendingReg = RegInit(false.B)
  val outValidReg    = RegInit(false.B)
  val outDataReg     = Reg(UInt(Sz3IntConstants.SampleBits.W))

  val errorValidReg  = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  val requestedCount = io.cfg.bits.sampleCount
  val cfgSupported =
    requestedCount >= 1.U && requestedCount <= maxSamples.U

  io.cfg.ready :=
    !activeReg && !drainingReg && !readPendingReg && !outValidReg &&
      !errorValidReg
  io.commit.ready := activeReg && !drainingReg

  io.out.valid             := outValidReg
  io.out.bits.samples(0)   := outDataReg
  io.out.bits.nSamples     := 1.U
  io.out.bits.frameStart   := drainIndexReg === 0.U
  io.out.bits.frameEnd     := drainIndexReg === sampleCountReg - 1.U

  io.error.valid := errorValidReg
  io.error.bits  := errorStatusReg
  errorValidReg  := false.B

  val drainAddress = drainIndexReg(addressBits - 1, 0)
  val outputIsLast = drainIndexReg === sampleCountReg - 1.U
  val nextDrainIndex = drainIndexReg + 1.U
  val nextDrainAddress = nextDrainIndex(addressBits - 1, 0)

  // Prefetch the next ordered value when the current output is accepted. This
  // yields one output every two cycles with a single synchronous read port.
  val firstRead =
    drainingReg && !readPendingReg && !outValidReg && valid(drainAddress)
  val chainedRead =
    io.out.fire && !outputIsLast && valid(nextDrainAddress)
  val issueRead = firstRead || chainedRead
  val readAddress = Mux(chainedRead, nextDrainAddress, drainAddress)
  val readData = values.read(readAddress, issueRead)

  when(issueRead) {
    readPendingReg := true.B
  }

  when(readPendingReg) {
    outDataReg     := readData
    outValidReg    := true.B
    readPendingReg := false.B
  }

  when(io.cfg.fire) {
    frameIdReg     := io.cfg.bits.frameId
    sampleCountReg := Mux(cfgSupported, requestedCount, 1.U)
    commitCountReg := 0.U
    drainIndexReg  := 0.U
    drainingReg    := false.B
    readPendingReg := false.B
    outValidReg    := false.B
    for (index <- 0 until maxSamples) {
      valid(index) := false.B
    }

    when(cfgSupported) {
      activeReg := true.B
    }.otherwise {
      activeReg      := false.B
      errorValidReg  := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  val commitInRange = io.commit.bits.sampleIndex < sampleCountReg
  val commitAddress = io.commit.bits.sampleIndex
  val duplicate = commitInRange && valid(commitAddress)
  val expectedLast = commitCountReg === sampleCountReg - 1.U
  val commitValid =
    io.commit.bits.frameId === frameIdReg &&
      commitInRange &&
      !duplicate &&
      io.commit.bits.frameStart === (commitCountReg === 0.U) &&
      io.commit.bits.frameEnd === expectedLast

  when(io.commit.fire) {
    when(commitValid) {
      values.write(commitAddress, io.commit.bits.value)
      valid(commitAddress) := true.B
      commitCountReg       := commitCountReg + 1.U

      when(expectedLast) {
        drainingReg   := true.B
        drainIndexReg := 0.U
      }
    }.otherwise {
      activeReg      := false.B
      drainingReg    := false.B
      readPendingReg := false.B
      outValidReg    := false.B
      errorValidReg  := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }
  }

  when(io.out.fire) {
    valid(drainAddress) := false.B
    outValidReg         := false.B

    when(outputIsLast) {
      activeReg      := false.B
      drainingReg    := false.B
      frameIdReg     := 0.U
      sampleCountReg := 1.U
      commitCountReg := 0.U
      drainIndexReg  := 0.U
      readPendingReg := false.B
    }.otherwise {
      drainIndexReg := nextDrainIndex
    }
  }
}

/** Emits the 64-sample synchronous-memory reorder candidate. */
object EmitSz3DecodedFrameReorderBufferSyncMem extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3DecodedFrameReorderBufferSyncMem(64),
    Array(
      "--target-dir",
      "build/sz3_decoded_frame_reorder_buffer_sync_mem"
    )
  )
}
