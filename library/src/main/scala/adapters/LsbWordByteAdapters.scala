/*
 * ReMoZ | adapters | ByteStreamToLsbWord, LsbWordToByteStream
 *
 * Materializes each 64-bit LSB-first word as eight little-endian file bytes.
 * - Definitions: LsbWordToByteStream, ByteStreamToLsbWord, EmitLsbWordToByteStream.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Materializes each 64-bit LSB-first word as eight little-endian file bytes.
  *
  * A final partial logical word is still emitted as eight bytes, exactly like
  * the C bitstream flush: meaningful low bits are retained and unused high bits
  * are zero. Logical word counts and frame markers are validated before bytes
  * are released.
  */
class LsbWordToByteStream extends Module {
  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new LsbBitWord(64)))
    val out   = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val wordReg = Reg(new LsbBitWord(64))
  val byteIndexReg = RegInit(0.U(3.W))
  val activeReg = RegInit(false.B)
  val frameOpenReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val inputInvalid =
    io.in.bits.validBits === 0.U ||
    io.in.bits.validBits > 64.U ||
    (io.in.bits.data >> io.in.bits.validBits).orR ||
    io.in.bits.frameStart === frameOpenReg ||
    (!io.in.bits.frameEnd && io.in.bits.validBits =/= 64.U)

  io.in.ready := !activeReg
  io.out.valid := activeReg
  io.out.bits.data := (wordReg.data >> (byteIndexReg << 3))(7, 0)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := wordReg.frameStart && byteIndexReg === 0.U
  io.out.bits.frameEnd := wordReg.frameEnd && byteIndexReg === 7.U
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.in.fire) {
    when(inputInvalid) {
      activeReg := false.B
      byteIndexReg := 0.U
      frameOpenReg := false.B
      errorValidReg := true.B
    }.otherwise {
      wordReg := io.in.bits
      byteIndexReg := 0.U
      activeReg := true.B
      frameOpenReg := true.B
    }
  }

  when(io.out.fire) {
    when(byteIndexReg === 7.U) {
      activeReg := false.B
      byteIndexReg := 0.U
      when(wordReg.frameEnd) {
        frameOpenReg := false.B
      }
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/**
  * Reassembles a scalar, little-endian file byte stream into 64-bit words.
  *
  * zfp files are always flushed to complete eight-byte storage words. A frame
  * ending before byte seven is rejected rather than silently inventing bytes;
  * all reconstructed words therefore carry 64 valid physical bits.
  */
class ByteStreamToLsbWord extends Module {
  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new LsbBitWord(64))
    val error = Valid(StreamStatus())
  })

  val bytesReg = RegInit(VecInit(Seq.fill(8)(0.U(8.W))))
  val byteIndexReg = RegInit(0.U(3.W))
  val groupStartReg = RegInit(false.B)
  val frameOpenReg = RegInit(false.B)
  val outReg = Reg(new LsbBitWord(64))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val pushedBytes = Wire(Vec(8, UInt(8.W)))
  for (index <- 0 until 8) {
    pushedBytes(index) := Mux(
      byteIndexReg === index.U,
      io.in.bits.data(7, 0),
      bytesReg(index)
    )
  }
  val markerInvalid = io.in.bits.frameStart =/= !frameOpenReg
  val structureInvalid =
    io.in.bits.nBytes =/= 1.U ||
    markerInvalid ||
    (io.in.bits.frameEnd && byteIndexReg =/= 7.U)

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    when(structureInvalid) {
      bytesReg := VecInit(Seq.fill(8)(0.U(8.W)))
      byteIndexReg := 0.U
      groupStartReg := false.B
      frameOpenReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
    }.otherwise {
      when(byteIndexReg === 0.U) {
        groupStartReg := io.in.bits.frameStart
      }
      bytesReg(byteIndexReg) := io.in.bits.data(7, 0)
      frameOpenReg := true.B

      when(byteIndexReg === 7.U) {
        outReg.data := pushedBytes.asUInt
        outReg.validBits := 64.U
        outReg.frameStart := groupStartReg
        outReg.frameEnd := io.in.bits.frameEnd
        outValidReg := true.B
        bytesReg := VecInit(Seq.fill(8)(0.U(8.W)))
        byteIndexReg := 0.U
        groupStartReg := false.B
        when(io.in.bits.frameEnd) {
          frameOpenReg := false.B
        }
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
      }
    }
  }
}

object EmitLsbWordToByteStream extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LsbWordToByteStream,
    Array("--target-dir", "build/lsb_word_to_byte_stream")
  )
}

object EmitByteStreamToLsbWord extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ByteStreamToLsbWord,
    Array("--target-dir", "build/byte_stream_to_lsb_word")
  )
}
