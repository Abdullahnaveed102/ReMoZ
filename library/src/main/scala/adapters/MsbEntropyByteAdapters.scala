/*
 * ReMoZ | adapters | MsbByteToEntropyBit, MsbEntropyBitToByte
 *
 * Packs one MSB-first entropy-bit frame into scalar bytes.
 * - Definitions: MsbEntropyBitToByte, MsbByteToEntropyBit, EmitMsbEntropyByteAdapters.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Packs one MSB-first entropy-bit frame into scalar bytes.
  *
  * The first transferred bit occupies bit 7. A short final byte is padded with
  * zeros in its least-significant positions. The separate frame-info result
  * retains the exact bit count for a standalone inverse, while SZ3's external
  * format may keep only the byte count and stop decoding after symbolCount.
  */
class MsbEntropyBitToByte(
    val maxBits: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(maxBits >= 1)
  private val countBits = log2Ceil(maxBits + 1)
  private val maxBytes = (maxBits + 7) / 8

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new EntropyByteUnpackConfig(
      maxBits,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new EntropyBitBeat))
    val out = Decoupled(new ByteBeat(1))
    val info = Decoupled(new EntropyByteFrameInfo(
      maxBits,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val configuredReg = RegInit(false.B)
  val frameIdReg = Reg(UInt(frameIdBits.W))
  val expectedBitsReg = Reg(UInt(countBits.W))
  val seenBitsReg = RegInit(0.U(countBits.W))
  val byteCountReg = RegInit(0.U(log2Ceil(maxBytes + 1).W))
  val bitInByteReg = RegInit(0.U(3.W))
  val bufferReg = RegInit(0.U(8.W))
  val outReg = Reg(new ByteBeat(1))
  val outValidReg = RegInit(false.B)
  val infoReg = Reg(new EntropyByteFrameInfo(maxBits, frameIdBits))
  val infoValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  io.cfg.ready :=
    !configuredReg && !outValidReg && !infoValidReg
  io.in.ready := configuredReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.info.valid := infoValidReg
  io.info.bits := infoReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }
  when(io.info.fire) {
    infoValidReg := false.B
  }

  when(io.cfg.fire) {
    when(io.cfg.bits.bitCount === 0.U ||
        io.cfg.bits.bitCount > maxBits.U) {
      errorValidReg := true.B
    }.otherwise {
      configuredReg := true.B
      frameIdReg := io.cfg.bits.frameId
      expectedBitsReg := io.cfg.bits.bitCount
      seenBitsReg := 0.U
      byteCountReg := 0.U
      bitInByteReg := 0.U
      bufferReg := 0.U
    }
  }

  when(io.in.fire) {
    val seenNext = seenBitsReg + 1.U
    val expectedStart = seenBitsReg === 0.U
    val expectedEnd = seenNext === expectedBitsReg
    val malformed =
      io.in.bits.frameStart =/= expectedStart ||
        io.in.bits.frameEnd =/= expectedEnd
    val completedByte =
      bufferReg | (io.in.bits.bit.asUInt << (7.U - bitInByteReg))
    val flush = bitInByteReg === 7.U || expectedEnd

    when(malformed) {
      configuredReg := false.B
      bufferReg := 0.U
      errorValidReg := true.B
    }.otherwise {
      seenBitsReg := seenNext
      when(flush) {
        outReg.data := completedByte
        outReg.nBytes := 1.U
        outReg.frameStart := byteCountReg === 0.U
        outReg.frameEnd := expectedEnd
        outValidReg := true.B
        byteCountReg := byteCountReg + 1.U
        bitInByteReg := 0.U
        bufferReg := 0.U
      }.otherwise {
        bufferReg := completedByte
        bitInByteReg := bitInByteReg + 1.U
      }

      when(expectedEnd) {
        configuredReg := false.B
        infoReg.frameId := frameIdReg
        infoReg.bitCount := expectedBitsReg
        infoReg.byteCount :=
          (Cat(0.U(1.W), expectedBitsReg) + 7.U) >> 3
        infoValidReg := true.B
      }
    }
  }
}

/**
  * Expands scalar bytes into an exact MSB-first entropy-bit frame.
  *
  * `bitCount` is authoritative: padding bits in the final byte are never
  * exposed. Byte markers and byte count are checked before any byte is used.
  */
class MsbByteToEntropyBit(
    val maxBits: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(maxBits >= 1)
  private val countBits = log2Ceil(maxBits + 1)
  private val maxBytes = (maxBits + 7) / 8

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new EntropyByteUnpackConfig(
      maxBits,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new EntropyBitBeat)
    val error = Valid(StreamStatus())
  })

  val configuredReg = RegInit(false.B)
  val bitCountReg = Reg(UInt(countBits.W))
  val emittedBitsReg = RegInit(0.U(countBits.W))
  val acceptedBytesReg =
    RegInit(0.U(log2Ceil(maxBytes + 1).W))
  val byteReg = RegInit(0.U(8.W))
  val bitIndexReg = RegInit(0.U(3.W))
  val byteActiveReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val expectedBytes =
    (Cat(0.U(1.W), bitCountReg) + 7.U) >> 3
  val expectedByteStart = acceptedBytesReg === 0.U
  val expectedByteEnd =
    acceptedBytesReg + 1.U === expectedBytes
  val malformedByte =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedByteStart ||
      io.in.bits.frameEnd =/= expectedByteEnd

  io.cfg.ready := !configuredReg && !byteActiveReg
  io.in.ready := configuredReg && !byteActiveReg
  io.out.valid := byteActiveReg
  io.out.bits.bit := byteReg(7.U - bitIndexReg)
  io.out.bits.frameStart := emittedBitsReg === 0.U
  io.out.bits.frameEnd :=
    emittedBitsReg + 1.U === bitCountReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(io.cfg.bits.bitCount === 0.U ||
        io.cfg.bits.bitCount > maxBits.U) {
      errorValidReg := true.B
    }.otherwise {
      configuredReg := true.B
      bitCountReg := io.cfg.bits.bitCount
      emittedBitsReg := 0.U
      acceptedBytesReg := 0.U
    }
  }

  when(io.in.fire) {
    when(malformedByte) {
      configuredReg := false.B
      byteActiveReg := false.B
      errorValidReg := true.B
    }.otherwise {
      byteReg := io.in.bits.data
      bitIndexReg := 0.U
      byteActiveReg := true.B
      acceptedBytesReg := acceptedBytesReg + 1.U
    }
  }

  when(io.out.fire) {
    val emittedNext = emittedBitsReg + 1.U
    emittedBitsReg := emittedNext
    when(emittedNext === bitCountReg) {
      byteActiveReg := false.B
      configuredReg := false.B
    }.elsewhen(bitIndexReg === 7.U) {
      byteActiveReg := false.B
      bitIndexReg := 0.U
    }.otherwise {
      bitIndexReg := bitIndexReg + 1.U
    }
  }
}

object EmitMsbEntropyByteAdapters extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MsbEntropyBitToByte(1024),
    Array("--target-dir", "build/msb_entropy_bit_to_byte")
  )
}
