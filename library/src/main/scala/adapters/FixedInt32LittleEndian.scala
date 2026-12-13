/*
 * ReMoZ | adapters | FixedInt32LittleEndianParser, FixedInt32LittleEndianSerializer
 *
 * Serializes a configured number of 32-bit bit patterns as little-endian bytes.
 * - Definitions: FixedInt32LittleEndianSerializer, FixedInt32LittleEndianParser,
 *   EmitFixedInt32LittleEndianSerializer.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes a configured number of 32-bit bit patterns as little-endian bytes.
  *
  * Values may represent signed or unsigned data; serialization preserves their
  * bits exactly. One input is reserved while its four scalar bytes are emitted,
  * so output data and frame markers remain stable under arbitrary backpressure.
  * A zero-item command completes without accepting input or producing bytes.
  */
class FixedInt32LittleEndianSerializer(
    val maxItems: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(maxItems >= 1)
  require(frameIdBits >= 1)

  private val itemCountBits = log2Ceil(maxItems + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new FixedInt32ByteFrameConfig(maxItems, frameIdBits)))
    val in = Flipped(Decoupled(UInt(32.W)))
    val out = Decoupled(new ByteBeat(1))
    val busy = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val activeReg = RegInit(false.B)
  val wordValidReg = RegInit(false.B)
  val itemCountReg = RegInit(0.U(itemCountBits.W))
  val itemIndexReg = RegInit(0.U(itemCountBits.W))
  val byteIndexReg = RegInit(0.U(2.W))
  val wordReg = Reg(UInt(32.W))
  val errorValidReg = RegInit(false.B)

  val cfgInvalid = io.cfg.bits.itemCount > maxItems.U

  io.cfg.ready := !activeReg && !wordValidReg
  io.in.ready := activeReg && !wordValidReg
  io.out.valid := wordValidReg
  io.out.bits.data := (wordReg >> (byteIndexReg << 3))(7, 0)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart :=
    itemIndexReg === 0.U && byteIndexReg === 0.U
  io.out.bits.frameEnd :=
    itemIndexReg + 1.U === itemCountReg && byteIndexReg === 3.U
  io.busy := activeReg || wordValidReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.UnsupportedConfig

  errorValidReg := false.B

  when(io.cfg.fire) {
    itemCountReg := io.cfg.bits.itemCount
    itemIndexReg := 0.U
    byteIndexReg := 0.U
    wordValidReg := false.B
    when(cfgInvalid) {
      activeReg := false.B
      errorValidReg := true.B
    }.otherwise {
      activeReg := io.cfg.bits.itemCount =/= 0.U
    }
  }

  when(io.in.fire) {
    wordReg := io.in.bits
    byteIndexReg := 0.U
    wordValidReg := true.B
  }

  when(io.out.fire) {
    when(byteIndexReg === 3.U) {
      wordValidReg := false.B
      byteIndexReg := 0.U
      when(itemIndexReg + 1.U === itemCountReg) {
        activeReg := false.B
        itemIndexReg := 0.U
      }.otherwise {
        itemIndexReg := itemIndexReg + 1.U
      }
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/**
  * Parses one exactly framed little-endian byte section into 32-bit patterns.
  *
  * The configured item count determines the only legal section length. Scalar
  * byte width, global frame markers, and the final four-byte boundary are
  * checked before a completed word is released. A malformed byte terminates
  * the frame and leaves the parser ready for a later clean command.
  */
class FixedInt32LittleEndianParser(
    val maxItems: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(maxItems >= 1)
  require(frameIdBits >= 1)

  private val itemCountBits = log2Ceil(maxItems + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new FixedInt32ByteFrameConfig(maxItems, frameIdBits)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(UInt(32.W))
    val busy = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val activeReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val itemCountReg = RegInit(0.U(itemCountBits.W))
  val itemIndexReg = RegInit(0.U(itemCountBits.W))
  val byteIndexReg = RegInit(0.U(2.W))
  val wordReg = RegInit(0.U(32.W))
  val outReg = Reg(UInt(32.W))
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  val cfgInvalid = io.cfg.bits.itemCount > maxItems.U
  val expectedStart =
    itemIndexReg === 0.U && byteIndexReg === 0.U
  val expectedEnd =
    itemIndexReg + 1.U === itemCountReg && byteIndexReg === 3.U
  val byteMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedStart ||
      io.in.bits.frameEnd =/= expectedEnd
  val shiftedByte =
    (io.in.bits.data(7, 0).pad(32) << (byteIndexReg << 3))(31, 0)
  val completedWord = wordReg | shiftedByte

  io.cfg.ready := !activeReg && !outValidReg
  io.in.ready := activeReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.busy := activeReg || outValidReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  errorValidReg := false.B

  when(io.cfg.fire) {
    itemCountReg := io.cfg.bits.itemCount
    itemIndexReg := 0.U
    byteIndexReg := 0.U
    wordReg := 0.U
    outValidReg := false.B
    when(cfgInvalid) {
      activeReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      activeReg := io.cfg.bits.itemCount =/= 0.U
    }
  }

  when(io.in.fire) {
    when(byteMalformed) {
      activeReg := false.B
      outValidReg := false.B
      itemIndexReg := 0.U
      byteIndexReg := 0.U
      wordReg := 0.U
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.elsewhen(byteIndexReg === 3.U) {
      outReg := completedWord
      outValidReg := true.B
      byteIndexReg := 0.U
      wordReg := 0.U
    }.otherwise {
      wordReg := completedWord
      byteIndexReg := byteIndexReg + 1.U
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(itemIndexReg + 1.U === itemCountReg) {
      activeReg := false.B
      itemIndexReg := 0.U
    }.otherwise {
      itemIndexReg := itemIndexReg + 1.U
    }
  }
}

object EmitFixedInt32LittleEndianSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FixedInt32LittleEndianSerializer(64),
    Array("--target-dir", "build/fixed_int32_little_endian_serializer")
  )
}

object EmitFixedInt32LittleEndianParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FixedInt32LittleEndianParser(64),
    Array("--target-dir", "build/fixed_int32_little_endian_parser")
  )
}
