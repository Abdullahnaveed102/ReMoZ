/*
 * ReMoZ | szx | SzxHeaderSerializer
 *
 * - Input: cfg (SzxCodecConfig).
 * - Outputs: out (ByteBeat), done (Bool).
 */

package modularhwcomp.formats.szx

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, SzxCodecConfig}

/**
  * Emits the 25-byte `SZx_simple_INT` stream header.
  *
  * Fields exactly follow the software reference: `ZXI1`, element width,
  * little-endian quantization step, little-endian block size, and little-endian
  * source count. A zero-length source ends on the final header byte; otherwise
  * block records continue the same byte frame.
  */
class SzxHeaderSerializer(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1, "SzxHeaderSerializer maxBlockSize must be positive")

  private val headerBytes = 25

  val io = IO(new Bundle {
    val cfg  = Flipped(Decoupled(new SzxCodecConfig(maxBlockSize)))
    val out  = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
  })

  val busyReg        = RegInit(false.B)
  val indexReg       = RegInit(0.U(log2Ceil(headerBytes).W))
  val elementBitsReg = RegInit(0.U(7.W))
  val quantStepReg   = RegInit(0.U(32.W))
  val blockSizeReg   = RegInit(0.U(64.W))
  val sourceCountReg = RegInit(0.U(64.W))

  val bytes = Wire(Vec(headerBytes, UInt(8.W)))
  bytes(0) := 'Z'.U
  bytes(1) := 'X'.U
  bytes(2) := 'I'.U
  bytes(3) := '1'.U
  bytes(4) := elementBitsReg
  for (index <- 0 until 4) {
    bytes(5 + index) := quantStepReg(8 * index + 7, 8 * index)
  }
  for (index <- 0 until 8) {
    bytes(9 + index)  := blockSizeReg(8 * index + 7, 8 * index)
    bytes(17 + index) := sourceCountReg(8 * index + 7, 8 * index)
  }

  io.cfg.ready           := !busyReg
  io.out.valid           := busyReg
  io.out.bits.data       := bytes(indexReg)
  io.out.bits.nBytes     := 1.U
  io.out.bits.frameStart := indexReg === 0.U
  io.out.bits.frameEnd   := sourceCountReg === 0.U && indexReg === (headerBytes - 1).U
  io.done                := io.out.fire && indexReg === (headerBytes - 1).U

  when(io.cfg.fire) {
    busyReg        := true.B
    indexReg       := 0.U
    elementBitsReg := io.cfg.bits.frame.elementBits
    quantStepReg   := io.cfg.bits.quantStep
    blockSizeReg   := io.cfg.bits.blockSize
    sourceCountReg := io.cfg.bits.frame.sourceItemCount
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
