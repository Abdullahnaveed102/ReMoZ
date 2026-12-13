/*
 * ReMoZ | sz3 | Sz3DecodedFrameReorderBuffer
 *
 * - Inputs: cfg (Sz3InterpolationConfig), commit (Sz3ReconstructedWrite).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Commits decoder reconstruction writes in SZ3 traversal order and drains the
  * completed frame in original sample-index order.
  *
  * The interpolation scheduler visits addresses non-sequentially, so exposing
  * reconstructed values directly would violate the public sample-stream
  * contract. This bounded store validates frame identity, visit markers,
  * in-range unique addresses, and the exact commit count before releasing any
  * output. Its register array is an intentionally simple baseline that can
  * later be replaced by a scheduled memory implementation.
  */
class Sz3DecodedFrameReorderBuffer(val maxSamples: Int = 64) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096)

  private val countBits   = log2Ceil(maxSamples + 1)
  private val addressBits = log2Ceil(maxSamples)

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new Sz3InterpolationConfig(maxSamples)))
    val commit = Flipped(Decoupled(new Sz3ReconstructedWrite(maxSamples)))
    val out    = Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
    val error  = Valid(StreamStatus())
  })

  val values = Reg(Vec(maxSamples, UInt(Sz3IntConstants.SampleBits.W)))
  val valid  = RegInit(VecInit(Seq.fill(maxSamples)(false.B)))

  val activeReg      = RegInit(false.B)
  val drainingReg    = RegInit(false.B)
  val frameIdReg     = RegInit(0.U(16.W))
  val sampleCountReg = RegInit(1.U(countBits.W))
  val commitCountReg = RegInit(0.U(countBits.W))
  val drainIndexReg  = RegInit(0.U(countBits.W))
  val errorValidReg  = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  val requestedCount = io.cfg.bits.sampleCount
  val cfgSupported =
    requestedCount >= 1.U && requestedCount <= maxSamples.U

  io.cfg.ready := !activeReg && !drainingReg && !errorValidReg
  io.commit.ready := activeReg && !drainingReg

  val drainAddress = drainIndexReg(addressBits - 1, 0)
  io.out.valid := drainingReg && valid(drainAddress)
  io.out.bits.samples(0) := values(drainAddress)
  io.out.bits.nSamples   := 1.U
  io.out.bits.frameStart := drainIndexReg === 0.U
  io.out.bits.frameEnd   := drainIndexReg === sampleCountReg - 1.U

  io.error.valid := errorValidReg
  io.error.bits  := errorStatusReg
  errorValidReg  := false.B

  when(io.cfg.fire) {
    frameIdReg     := io.cfg.bits.frameId
    sampleCountReg := Mux(cfgSupported, requestedCount, 1.U)
    commitCountReg := 0.U
    drainIndexReg  := 0.U
    drainingReg    := false.B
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
      values(commitAddress) := io.commit.bits.value
      valid(commitAddress)  := true.B
      commitCountReg        := commitCountReg + 1.U

      when(expectedLast) {
        drainingReg   := true.B
        drainIndexReg := 0.U
      }
    }.otherwise {
      activeReg      := false.B
      drainingReg    := false.B
      errorValidReg  := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }
  }

  when(io.out.fire) {
    valid(drainAddress) := false.B
    when(io.out.bits.frameEnd) {
      activeReg      := false.B
      drainingReg    := false.B
      frameIdReg     := 0.U
      sampleCountReg := 1.U
      commitCountReg := 0.U
      drainIndexReg  := 0.U
    }.otherwise {
      drainIndexReg := drainIndexReg + 1.U
    }
  }
}

/** Emits the 64-sample decoder reorder baseline. */
object EmitSz3DecodedFrameReorderBuffer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3DecodedFrameReorderBuffer(64),
    Array("--target-dir", "build/sz3_decoded_frame_reorder_buffer")
  )
}
