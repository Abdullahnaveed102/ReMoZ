/*
 * ReMoZ | coding | PositionFlagBitmapPacker, PositionFlagBitmapParser
 *
 * Pack one flag per position and recover the flags in order.
 * - Position p occupies bit p % 8 of byte p / 8.
 * - The count distinguishes valid flags from zero padding in the last byte.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Packs an ordered Boolean stream into canonical LSB-position bitmap bytes.
  *
  * Position `p` occupies bit `p % 8` of byte `p / 8`.  The final byte is
  * emitted after the configured position count and every unused high bit is
  * zero.  Configuration and flag markers are checked before the affected byte
  * is exposed.  Earlier complete bytes cannot be retracted after a later
  * protocol error, so a parent requiring block atomicity must retain them
  * until this transaction completes.
  */
class PositionFlagBitmapPacker(
    val maxPositions: Int = 64
) extends Module {
  require(
    maxPositions >= 1 && maxPositions <= 4096,
    "position-flag bitmap capacity must be in [1, 4096]"
  )

  private val CountBits = log2Ceil(maxPositions + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PositionFlagBitmapConfig(maxPositions)))
    val in = Flipped(Decoupled(new PositionFlagBeat))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val activeReg = RegInit(false.B)
  private val positionCountReg = RegInit(0.U(CountBits.W))
  private val positionIndexReg = RegInit(0.U(CountBits.W))
  private val bitIndexReg = RegInit(0.U(3.W))
  private val byteReg = RegInit(0.U(8.W))
  private val outReg = Reg(new ByteBeat(1))
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := !activeReg && !outValidReg
  io.in.ready := activeReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := activeReg || outValidReg

  errorValidReg := false.B

  private val configSupported =
    io.cfg.bits.positionCount >= 1.U &&
      io.cfg.bits.positionCount <= maxPositions.U

  when(io.cfg.fire) {
    positionIndexReg := 0.U
    bitIndexReg := 0.U
    byteReg := 0.U
    when(configSupported) {
      positionCountReg := io.cfg.bits.positionCount
      activeReg := true.B
    }.otherwise {
      positionCountReg := 0.U
      activeReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
  }

  private val firstPosition = positionIndexReg === 0.U
  private val firstByte = positionIndexReg < 8.U
  private val finalPosition =
    positionIndexReg +& 1.U === positionCountReg
  private val markerMalformed =
    io.in.bits.frameStart =/= firstPosition ||
      io.in.bits.frameEnd =/= finalPosition
  private val completedByte = byteReg |
    (io.in.bits.flag.asUInt << bitIndexReg)(7, 0)
  private val byteComplete = bitIndexReg === 7.U || finalPosition

  when(io.in.fire) {
    when(markerMalformed) {
      activeReg := false.B
      positionCountReg := 0.U
      positionIndexReg := 0.U
      bitIndexReg := 0.U
      byteReg := 0.U
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.otherwise {
      when(byteComplete) {
        outReg.data := completedByte
        outReg.nBytes := 1.U
        outReg.frameStart := firstByte
        outReg.frameEnd := finalPosition
        outValidReg := true.B
        bitIndexReg := 0.U
        byteReg := 0.U
      }.otherwise {
        byteReg := completedByte
        bitIndexReg := bitIndexReg + 1.U
      }

      when(finalPosition) {
        activeReg := false.B
        positionCountReg := 0.U
        positionIndexReg := 0.U
      }.otherwise {
        positionIndexReg := positionIndexReg + 1.U
      }
    }
  }
}

/**
  * Strict inverse of [[PositionFlagBitmapPacker]].
  *
  * Each accepted byte is retained while its active low-order bits are emitted
  * as one ordered flag per transfer.  Byte markers must match the configured
  * extent, and high bits above the final position must be zero.  A malformed
  * byte produces no flag from that byte and returns the module to its clean
  * configuration boundary.
  */
class PositionFlagBitmapParser(
    val maxPositions: Int = 64
) extends Module {
  require(
    maxPositions >= 1 && maxPositions <= 4096,
    "position-flag bitmap capacity must be in [1, 4096]"
  )

  private val CountBits = log2Ceil(maxPositions + 1)
  private val ActiveBitsWidth = math.max(4, CountBits)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PositionFlagBitmapConfig(maxPositions)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new PositionFlagBeat)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val activeReg = RegInit(false.B)
  private val positionCountReg = RegInit(0.U(CountBits.W))
  private val positionIndexReg = RegInit(0.U(CountBits.W))
  private val bitIndexReg = RegInit(0.U(3.W))
  private val byteReg = RegInit(0.U(8.W))
  private val byteValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  io.cfg.ready := !activeReg && !byteValidReg
  io.in.ready := activeReg && !byteValidReg
  io.out.valid := byteValidReg
  io.out.bits.flag := byteReg(bitIndexReg)
  io.out.bits.frameStart := positionIndexReg === 0.U
  io.out.bits.frameEnd :=
    positionIndexReg +& 1.U === positionCountReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := activeReg || byteValidReg

  errorValidReg := false.B

  private val configSupported =
    io.cfg.bits.positionCount >= 1.U &&
      io.cfg.bits.positionCount <= maxPositions.U

  when(io.cfg.fire) {
    positionIndexReg := 0.U
    bitIndexReg := 0.U
    byteReg := 0.U
    byteValidReg := false.B
    when(configSupported) {
      positionCountReg := io.cfg.bits.positionCount
      activeReg := true.B
    }.otherwise {
      positionCountReg := 0.U
      activeReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  private val positionsRemaining =
    positionCountReg - positionIndexReg
  private val finalByte = positionsRemaining <= 8.U
  private val activeBitsInByte = Mux(
    finalByte,
    positionsRemaining.pad(ActiveBitsWidth),
    8.U(ActiveBitsWidth.W)
  )
  private val markerMalformed =
    io.in.bits.frameStart =/= (positionIndexReg === 0.U) ||
      io.in.bits.frameEnd =/= finalByte
  private val paddingMalformed =
    finalByte && activeBitsInByte =/= 8.U &&
      (io.in.bits.data >> activeBitsInByte).orR
  private val inputMalformed =
    io.in.bits.nBytes =/= 1.U || markerMalformed || paddingMalformed

  when(io.in.fire) {
    when(inputMalformed) {
      activeReg := false.B
      positionCountReg := 0.U
      positionIndexReg := 0.U
      bitIndexReg := 0.U
      byteReg := 0.U
      byteValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      byteReg := io.in.bits.data(7, 0)
      bitIndexReg := 0.U
      byteValidReg := true.B
    }
  }

  when(io.out.fire) {
    val finalPosition =
      positionIndexReg +& 1.U === positionCountReg
    when(finalPosition) {
      activeReg := false.B
      positionCountReg := 0.U
      positionIndexReg := 0.U
      bitIndexReg := 0.U
      byteReg := 0.U
      byteValidReg := false.B
    }.otherwise {
      positionIndexReg := positionIndexReg + 1.U
      when(bitIndexReg === 7.U) {
        bitIndexReg := 0.U
        byteReg := 0.U
        byteValidReg := false.B
      }.otherwise {
        bitIndexReg := bitIndexReg + 1.U
      }
    }
  }
}

object EmitPositionFlagBitmapPacker64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PositionFlagBitmapPacker(64),
    Array("--target-dir", "build/position_flag_bitmap_packer64")
  )
}

object EmitPositionFlagBitmapParser64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PositionFlagBitmapParser(64),
    Array("--target-dir", "build/position_flag_bitmap_parser64")
  )
}
