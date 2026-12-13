/*
 * ReMoZ | shared / lz | LzFourByteWindowAssembler
 *
 * - Inputs: cfg (LzGreedyConfig), in (ByteBeat).
 * - Outputs: out (LzWindow), done (LzWindowSummary), error (StreamStatus).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Forms ordered little-endian four-byte windows from a scalar source stream.
  *
  * The stage validates the declared byte count and frame markers, emits only
  * positions allowed by the configured search-lookahead policy, and continues
  * consuming the reserved tail after the final search window. Its completion
  * record is held until accepted, including for empty and short frames.
  */
class LzFourByteWindowAssembler(
    val maxFrameBytes: Int = 64,
    val minMatchLength: Int = 4,
    val outputHandoff:Boolean=false
) extends Module {
  def this(n:Int,min:Int)=this(n,min,false)
  require(maxFrameBytes >= 4)
  require(minMatchLength >= 1 && minMatchLength <= 255)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new LzGreedyConfig))
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new LzWindow)
    val done  = Decoupled(new LzWindowSummary)
    val error = Valid(StreamStatus())
  })

  val activeReg = RegInit(false.B)
  val inputDoneReg = RegInit(false.B)
  val windowsDoneReg = RegInit(false.B)
  val hasWindowsReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val sourceBytesReg = RegInit(0.U(32.W))
  val scanEndReg = RegInit(0.U(32.W))
  val receivedReg = RegInit(0.U(32.W))
  val windowCountReg = RegInit(0.U(32.W))
  val shiftReg = RegInit(0.U(32.W))
  val outReg = Reg(new LzWindow)
  val outValidReg = RegInit(false.B)
  val doneReg = Reg(new LzWindowSummary)
  val doneValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := !activeReg && !outValidReg && !doneValidReg
  io.in.ready := activeReg && !inputDoneReg && (!outValidReg || (outputHandoff.B && io.out.ready))
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.done.valid := doneValidReg
  io.done.bits := doneReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.done.fire) {
    doneValidReg := false.B
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(io.out.bits.frameEnd) {
      windowsDoneReg := true.B
      when(inputDoneReg) {
        activeReg := false.B
        doneReg.frameId := frameIdReg
        doneReg.sourceBytes := sourceBytesReg
        doneReg.windowCount := windowCountReg
        doneValidReg := true.B
      }
    }
  }

  when(io.cfg.fire) {
    val minimumSearch = io.cfg.bits.reservedTailBytes +& minMatchLength.U
    val supported = io.cfg.bits.sourceBytes <= maxFrameBytes.U &&
      io.cfg.bits.maxOffset =/= 0.U &&
      io.cfg.bits.searchLookaheadBytes >= minimumSearch
    val hasWindows = io.cfg.bits.sourceBytes >=
      io.cfg.bits.searchLookaheadBytes

    frameIdReg := io.cfg.bits.frameId
    sourceBytesReg := io.cfg.bits.sourceBytes
    scanEndReg := io.cfg.bits.sourceBytes -
      io.cfg.bits.searchLookaheadBytes
    receivedReg := 0.U
    windowCountReg := 0.U
    shiftReg := 0.U
    outValidReg := false.B
    inputDoneReg := io.cfg.bits.sourceBytes === 0.U
    hasWindowsReg := hasWindows
    windowsDoneReg := !hasWindows

    when(!supported) {
      activeReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.elsewhen(io.cfg.bits.sourceBytes === 0.U) {
      activeReg := false.B
      doneReg.frameId := io.cfg.bits.frameId
      doneReg.sourceBytes := 0.U
      doneReg.windowCount := 0.U
      doneValidReg := true.B
    }.otherwise {
      activeReg := true.B
    }
  }

  when(io.in.fire) {
    val nextReceived = receivedReg + 1.U
    val position = receivedReg - 3.U
    val nextWindow = Cat(io.in.bits.data(7, 0), shiftReg(23, 0))
    val protocolInvalid = io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (receivedReg === 0.U) ||
      io.in.bits.frameEnd =/= (nextReceived === sourceBytesReg)

    when(protocolInvalid) {
      activeReg := false.B
      inputDoneReg := false.B
      windowsDoneReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.otherwise {
      receivedReg := nextReceived

      when(receivedReg === 0.U) {
        shiftReg := io.in.bits.data(7, 0)
      }.elsewhen(receivedReg === 1.U) {
        shiftReg := shiftReg | (io.in.bits.data(7, 0) << 8)
      }.elsewhen(receivedReg === 2.U) {
        shiftReg := shiftReg | (io.in.bits.data(7, 0) << 16)
      }.otherwise {
        shiftReg := nextWindow(31, 8)
        when(hasWindowsReg && position <= scanEndReg) {
          outReg.word := nextWindow
          outReg.position := position
          outReg.frameStart := position === 0.U
          outReg.frameEnd := position === scanEndReg
          outValidReg := true.B
          windowCountReg := windowCountReg + 1.U
        }
      }

      when(io.in.bits.frameEnd) {
        inputDoneReg := true.B
        when(windowsDoneReg || !hasWindowsReg || (outputHandoff.B && io.out.fire && io.out.bits.frameEnd)) {
          activeReg := false.B
          doneReg.frameId := frameIdReg
          doneReg.sourceBytes := sourceBytesReg
          doneReg.windowCount := windowCountReg
          doneValidReg := true.B
        }
      }
    }
  }
}

object EmitLzFourByteWindowAssembler extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzFourByteWindowAssembler(64, 4),
    Array("--target-dir", "build/lz_four_byte_window_assembler")
  )
}
