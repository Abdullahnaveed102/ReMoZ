/*
 * ReMoZ | zfp | ZfpHeaderSerializer
 *
 * - Input: in (ZfpInt32EmbeddedStreamConfig).
 * - Outputs: out (LsbBitField), error (StreamStatus).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes zfp's exact 96-bit reversible 1D int32 header.
  *
  * Bits are LSB-first: ASCII `zfp`, codec version five, the 52-bit field
  * metadata, and reversible mode 2176. The metadata stores `(count - 1)` in
  * bits 4..51; its low type and dimensionality fields are both zero for int32
  * and one dimension. No byte or word padding is inserted after this field.
  */
class ZfpHeaderSerializer extends Module {
  import ZfpInt32FileFormat._

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new ZfpInt32EmbeddedStreamConfig))
    val out   = Decoupled(new LsbBitField(HeaderBits))
    val error = Valid(StreamStatus())
  })

  val outReg = Reg(new LsbBitField(HeaderBits))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.UnsupportedConfig
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    val supported = io.in.bits.sourceItemCount =/= 0.U &&
      io.in.bits.sourceItemCount <= MaxHeaderItems.U
    val countMinusOne = io.in.bits.sourceItemCount - 1.U
    val metadata = Cat(countMinusOne(47, 0), 0.U(4.W))

    when(supported) {
      // Cat places the magic/version at the low, earliest 32 stream bits.
      outReg.data := Cat(
        ReversibleMode.U(12.W),
        metadata,
        "h0570667a".U(32.W)
      )
      outReg.bitCount := HeaderBits.U
      outReg.frameStart := true.B
      outReg.frameEnd := false.B
      outValidReg := true.B
    }.otherwise {
      outValidReg := false.B
      errorValidReg := true.B
    }
  }
}

object EmitZfpHeaderSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpHeaderSerializer,
    Array("--target-dir", "build/zfp_header_serializer")
  )
}
