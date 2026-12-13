/*
 * ReMoZ | adapters | FramePassThrough
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Contract reference module for a configured byte-frame transaction.
  *
  * Data is intentionally unchanged. The useful behavior is the lifecycle:
  * one command is accepted, byte counts are checked at frame boundaries, and
  * one completion result is held until consumed. More complicated pipelines
  * use the same control pattern around their streaming cores.
  */
class FramePassThrough(val busBytes: Int = 4, val moduleId: Int = 1) extends Module {
  require(busBytes >= 1, "FramePassThrough busBytes must be positive")
  require(moduleId >= 0 && moduleId < (1 << 16), "moduleId must fit in 16 bits")

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new ByteBeat(busBytes)))
    val out    = Decoupled(new ByteBeat(busBytes))
    val result = Decoupled(new FrameResult(1))
  })

  val activeReg        = RegInit(false.B)
  val resultValidReg   = RegInit(false.B)
  val frameIdReg       = RegInit(0.U(16.W))
  val countKnownReg    = RegInit(false.B)
  val expectedCountReg = RegInit(0.U(64.W))
  val byteCountReg     = RegInit(0.U(64.W))
  val resultReg        = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg

  io.out.valid := activeReg && io.in.valid
  io.out.bits  := io.in.bits
  io.in.ready  := activeReg && io.out.ready

  io.result.valid := resultValidReg
  io.result.bits  := resultReg

  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    assert(io.cfg.bits.contractVersion === ProtocolVersion.current.U,
      "FramePassThrough: unsupported protocol version")

    activeReg        := io.cfg.bits.inputItemCount =/= 0.U || !io.cfg.bits.inputCountKnown
    frameIdReg       := io.cfg.bits.frameId
    countKnownReg    := io.cfg.bits.inputCountKnown
    expectedCountReg := io.cfg.bits.inputItemCount
    byteCountReg     := 0.U

    // A known empty frame has no data beat, but still completes normally.
    when(io.cfg.bits.inputCountKnown && io.cfg.bits.inputItemCount === 0.U) {
      resultReg.frameId        := io.cfg.bits.frameId
      resultReg.status         := StreamStatus.Success
      resultReg.sourceId       := moduleId.U
      resultReg.inputItems     := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount     := 0.U
      resultValidReg           := true.B
    }
  }

  when(io.in.fire) {
    val nextCount = byteCountReg + io.in.bits.nBytes

    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= busBytes.U,
      "FramePassThrough: nBytes is outside the physical beat width")
    assert(io.in.bits.frameStart === (byteCountReg === 0.U),
      "FramePassThrough: frameStart must mark exactly the first transfer")
    when(countKnownReg) {
      assert(nextCount <= expectedCountReg,
        "FramePassThrough: accepted more bytes than the command declared")
    }

    byteCountReg := nextCount

    when(io.in.bits.frameEnd) {
      when(countKnownReg) {
        assert(nextCount === expectedCountReg,
          "FramePassThrough: final byte count differs from the command")
      }

      activeReg                := false.B
      resultReg.frameId        := frameIdReg
      resultReg.status         := StreamStatus.Success
      resultReg.sourceId       := moduleId.U
      resultReg.inputItems     := nextCount
      resultReg.outputItems(0) := nextCount
      resultReg.outputBytes(0) := nextCount
      resultReg.blockCount     := 1.U
      resultValidReg           := true.B
    }
  }
}

/** Emits a small contract-reference RTL design for synthesis smoke tests. */
object EmitFramePassThrough extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramePassThrough(busBytes = 4),
    Array("--target-dir", "build/frame_pass_through")
  )
}
