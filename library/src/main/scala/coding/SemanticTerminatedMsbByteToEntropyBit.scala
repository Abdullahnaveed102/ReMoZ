/*
 * ReMoZ | coding | SemanticTerminatedMsbByteToEntropyBit
 *
 * - Inputs: cfg (EntropyByteCountConfig), in (ByteBeat), logicalEnd (Bool).
 * - Outputs: out (EntropyBitBeat), info (EntropyByteFrameInfo), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Expands a physically bounded byte frame until its consumer recognizes the
  * current bit as the logical end of the payload.
  *
  * This boundary is useful for self-delimiting grammars: the container knows
  * only its byte count, while the downstream parser knows when the last field
  * is complete. `logicalEnd` is meaningful only while `out.valid` is high and
  * must remain stable during a stall. A logical end is accepted only inside
  * the final physical byte and only when all following low bits are zero.
  * Conversely, consuming the last physical bit without `logicalEnd` reports a
  * malformed stream. The exact logical bit count is therefore derived rather
  * than supplied as an out-of-band side channel.
  */
class SemanticTerminatedMsbByteToEntropyBit(
    val maxBytes: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(maxBytes >= 1)
  require(maxBytes <= (Int.MaxValue - 1) / 8,
    "semantic MSB adapter byte capacity exceeds its safe bit counter range")
  require(frameIdBits >= 1)

  private val MaxBits = maxBytes * 8
  private val ByteCountBits = log2Ceil(maxBytes + 1)
  private val BitCountBits = log2Ceil(MaxBits + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new EntropyByteCountConfig(maxBytes, frameIdBits)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val logicalEnd = Input(Bool())
    val out = Decoupled(new EntropyBitBeat)
    val info = Decoupled(new EntropyByteFrameInfo(MaxBits, frameIdBits))
    val error = Valid(StreamStatus())
  })

  private val activeReg = RegInit(false.B)
  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val byteCountReg = Reg(UInt(ByteCountBits.W))
  private val acceptedBytesReg = RegInit(0.U(ByteCountBits.W))
  private val emittedBitsReg = RegInit(0.U(BitCountBits.W))

  private val byteReg = RegInit(0.U(8.W))
  private val finalByteReg = RegInit(false.B)
  private val bitIndexReg = RegInit(0.U(3.W))
  private val byteActiveReg = RegInit(false.B)

  private val infoReg = Reg(
    new EntropyByteFrameInfo(MaxBits, frameIdBits))
  private val infoValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  private def abort(status: StreamStatus.Type): Unit = {
    activeReg := false.B
    byteActiveReg := false.B
    acceptedBytesReg := 0.U
    emittedBitsReg := 0.U
    infoValidReg := false.B
    errorValidReg := true.B
    errorStatusReg := status
  }

  errorValidReg := false.B

  io.cfg.ready := !activeReg && !byteActiveReg && !infoValidReg

  private val expectedStart = acceptedBytesReg === 0.U
  private val expectedEnd = acceptedBytesReg +& 1.U === byteCountReg
  private val malformedByte = io.in.bits.nBytes =/= 1.U ||
    io.in.bits.frameStart =/= expectedStart ||
    io.in.bits.frameEnd =/= expectedEnd

  io.in.ready := activeReg && !byteActiveReg

  private val currentBit = byteReg(7.U - bitIndexReg)
  private val bitsAfterCurrent = 7.U - bitIndexReg
  private val paddingMaskWide = (1.U(9.W) << bitsAfterCurrent) - 1.U
  private val paddingNonzero =
    (byteReg & paddingMaskWide(7, 0)).orR
  private val invalidLogicalEnd = io.logicalEnd &&
    (!finalByteReg || paddingNonzero)

  io.out.valid := byteActiveReg && !invalidLogicalEnd
  io.out.bits.bit := currentBit
  io.out.bits.frameStart := emittedBitsReg === 0.U
  io.out.bits.frameEnd := io.logicalEnd

  io.info.valid := infoValidReg
  io.info.bits := infoReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  when(io.info.fire) {
    infoValidReg := false.B
  }

  when(io.cfg.fire) {
    when(io.cfg.bits.byteCount === 0.U ||
        io.cfg.bits.byteCount > maxBytes.U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      activeReg := true.B
      frameIdReg := io.cfg.bits.frameId
      byteCountReg := io.cfg.bits.byteCount
      acceptedBytesReg := 0.U
      emittedBitsReg := 0.U
      bitIndexReg := 0.U
    }
  }

  when(io.in.fire) {
    when(malformedByte) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      byteReg := io.in.bits.data(7, 0)
      finalByteReg := io.in.bits.frameEnd
      bitIndexReg := 0.U
      byteActiveReg := true.B
      acceptedBytesReg := acceptedBytesReg + 1.U
    }
  }

  // A bad semantic terminator is rejected before that terminal bit transfers.
  when(byteActiveReg && invalidLogicalEnd) {
    abort(StreamStatus.MalformedStream)
  }

  when(io.out.fire) {
    val emittedNext = emittedBitsReg + 1.U
    emittedBitsReg := emittedNext
    when(io.logicalEnd) {
      activeReg := false.B
      byteActiveReg := false.B
      infoReg.frameId := frameIdReg
      infoReg.bitCount := emittedNext
      infoReg.byteCount := byteCountReg
      infoValidReg := true.B
    }.elsewhen(finalByteReg && bitIndexReg === 7.U) {
      // The physical extent ended before the consumer's grammar did.
      abort(StreamStatus.MalformedStream)
    }.elsewhen(bitIndexReg === 7.U) {
      byteActiveReg := false.B
      bitIndexReg := 0.U
    }.otherwise {
      bitIndexReg := bitIndexReg + 1.U
    }
  }
}

/** Emits the selected full-frame semantic MSB byte boundary. */
object EmitSemanticTerminatedMsbByteToEntropyBitB8224 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SemanticTerminatedMsbByteToEntropyBit(8224, 16),
    Array(
      "--target-dir",
      "build/semantic_terminated_msb_byte_to_entropy_bit_b8224"))
}
