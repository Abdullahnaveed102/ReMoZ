/*
 * ReMoZ | adapters | FramedMsbEntropyBitToByte
 *
 * - Inputs: cfg (EntropyBitPackConfig), in (EntropyBitBeat).
 * - Outputs: out (ByteBeat), info (EntropyByteFrameInfo), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Packs a self-terminating MSB-first entropy-bit frame into scalar bytes.
  *
  * The logical bit count is learned from the transferred `frameEnd`, so this
  * adapter can sit directly behind a variable-length prefix encoder. The first
  * bit occupies bit seven, and a short final byte is zero-filled in its low
  * positions. Byte output and final count metadata are independently reserved
  * until accepted.
  */
class FramedMsbEntropyBitToByte(
    val maxBits: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(maxBits >= 1)
  require(maxBits <= Int.MaxValue - 7)
  require(frameIdBits >= 1)

  private val countBits = log2Ceil(maxBits + 1)
  private val maxBytes = (maxBits + 7) / 8
  private val byteCountBits = log2Ceil(maxBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new EntropyBitPackConfig(frameIdBits)))
    val in = Flipped(Decoupled(new EntropyBitBeat))
    val out = Decoupled(new ByteBeat(1))
    val info = Decoupled(new EntropyByteFrameInfo(maxBits, frameIdBits))
    val error = Valid(StreamStatus())
  })

  val configuredReg = RegInit(false.B)
  val frameIdReg = Reg(UInt(frameIdBits.W))
  val seenBitsReg = RegInit(0.U(countBits.W))
  val byteCountReg = RegInit(0.U(byteCountBits.W))
  val bitInByteReg = RegInit(0.U(3.W))
  val bufferReg = RegInit(0.U(8.W))
  val outReg = Reg(new ByteBeat(1))
  val outValidReg = RegInit(false.B)
  val infoReg = Reg(new EntropyByteFrameInfo(maxBits, frameIdBits))
  val infoValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready :=
    !configuredReg && !outValidReg && !infoValidReg
  io.in.ready :=
    configuredReg && !outValidReg && !infoValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.info.valid := infoValidReg
  io.info.bits := infoReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }
  when(io.info.fire) {
    infoValidReg := false.B
  }

  when(io.cfg.fire) {
    configuredReg := true.B
    frameIdReg := io.cfg.bits.frameId
    seenBitsReg := 0.U
    byteCountReg := 0.U
    bitInByteReg := 0.U
    bufferReg := 0.U
  }

  when(io.in.fire) {
    val seenNext = seenBitsReg + 1.U
    val expectedStart = seenBitsReg === 0.U
    val markerMalformed =
      io.in.bits.frameStart =/= expectedStart
    val capacityMalformed =
      seenNext === maxBits.U && !io.in.bits.frameEnd
    val malformed = markerMalformed || capacityMalformed
    val completedByte =
      bufferReg | (io.in.bits.bit.asUInt << (7.U - bitInByteReg))
    val flush = bitInByteReg === 7.U || io.in.bits.frameEnd
    val byteCountNext = byteCountReg + 1.U

    when(malformed) {
      configuredReg := false.B
      seenBitsReg := 0.U
      byteCountReg := 0.U
      bitInByteReg := 0.U
      bufferReg := 0.U
      outValidReg := false.B
      infoValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := Mux(
        capacityMalformed,
        StreamStatus.CapacityExceeded,
        StreamStatus.ProtocolViolation
      )
    }.otherwise {
      seenBitsReg := seenNext
      when(flush) {
        outReg.data := completedByte
        outReg.nBytes := 1.U
        outReg.frameStart := byteCountReg === 0.U
        outReg.frameEnd := io.in.bits.frameEnd
        outValidReg := true.B
        byteCountReg := byteCountNext
        bitInByteReg := 0.U
        bufferReg := 0.U
      }.otherwise {
        bufferReg := completedByte
        bitInByteReg := bitInByteReg + 1.U
      }

      when(io.in.bits.frameEnd) {
        configuredReg := false.B
        infoReg.frameId := frameIdReg
        infoReg.bitCount := seenNext
        infoReg.byteCount := byteCountNext
        infoValidReg := true.B
      }
    }
  }
}

object EmitFramedMsbEntropyBitToByte extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedMsbEntropyBitToByte(1024),
    Array("--target-dir", "build/framed_msb_entropy_bit_to_byte")
  )
}
