/*
 * ReMoZ | streamvbyte | StreamVByteHeaderSerializer
 *
 * - Input: cfg (FrameCommand).
 * - Outputs: out (ByteBeat), done (Bool).
 */

package modularhwcomp.formats.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Emits the exact 16-byte project StreamVByte SVBI header.
  *
  * The format is SVBI, version one, element width, two reserved zero bytes,
  * and a little-endian 64-bit source count. An empty frame ends on the final
  * header byte; a nonempty frame continues with its key and data regions.
  */
class StreamVByteHeaderSerializer extends Module {
  private val headerBytes = StreamVByteConstants.HeaderBytes

  val io = IO(new Bundle {
    val cfg  = Flipped(Decoupled(new FrameCommand))
    val out  = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
  })

  val busyReg        = RegInit(false.B)
  val indexReg       = RegInit(0.U(log2Ceil(headerBytes).W))
  val elementBitsReg = RegInit(0.U(7.W))
  val sourceCountReg = RegInit(0.U(64.W))

  val bytes = Wire(Vec(headerBytes, UInt(8.W)))
  bytes(0) := 'S'.U
  bytes(1) := 'V'.U
  bytes(2) := 'B'.U
  bytes(3) := 'I'.U
  bytes(4) := 1.U
  bytes(5) := elementBitsReg
  bytes(6) := 0.U
  bytes(7) := 0.U
  for (index <- 0 until 8) {
    bytes(8 + index) := sourceCountReg(8 * index + 7, 8 * index)
  }

  io.cfg.ready           := !busyReg
  io.out.valid           := busyReg
  io.out.bits.data       := bytes(indexReg)
  io.out.bits.nBytes     := 1.U
  io.out.bits.frameStart := indexReg === 0.U
  io.out.bits.frameEnd   := sourceCountReg === 0.U &&
    indexReg === (headerBytes - 1).U
  io.done := io.out.fire && indexReg === (headerBytes - 1).U

  when(io.cfg.fire) {
    busyReg        := true.B
    indexReg       := 0.U
    elementBitsReg := io.cfg.bits.elementBits
    sourceCountReg := io.cfg.bits.sourceItemCount
  }

  when(io.out.fire) {
    when(indexReg === (headerBytes - 1).U) {
      busyReg  := false.B
      indexReg := 0.U
    }.otherwise {
      indexReg := indexReg + 1.U
    }
  }
}

/** Emits the standalone StreamVByte header serializer for RTL inspection. */
object EmitStreamVByteHeaderSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteHeaderSerializer,
    Array("--target-dir", "build/streamvbyte_header_serializer")
  )
}
