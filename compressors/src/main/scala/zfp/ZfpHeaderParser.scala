/*
 * ReMoZ | zfp | ZfpHeaderParser
 *
 * - Input: in (LsbBitField).
 * - Outputs: out (ZfpInt32DecodedHeader), error (StreamStatus).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Validates and decodes the exact 96-bit reversible 1D int32 zfp header.
  *
  * Magic, version, type, dimensionality, mode, field width, and logical frame
  * markers are checked before the recovered nonzero source count is released.
  * The parser intentionally does not own a reservoir so a file reader can keep
  * header and embedded body bits aligned in the same physical word stream.
  */
class ZfpHeaderParser extends Module {
  import ZfpInt32FileFormat._

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new LsbBitField(HeaderBits)))
    val out   = Decoupled(new ZfpInt32DecodedHeader)
    val error = Valid(StreamStatus())
  })

  val outReg = Reg(new ZfpInt32DecodedHeader)
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val metadata = io.in.bits.data(83, 32)
  val sourceItemCount =
    Cat(0.U(16.W), metadata(51, 4)) + 1.U
  val invalid =
    io.in.bits.bitCount =/= HeaderBits.U ||
    !io.in.bits.frameStart ||
    io.in.bits.frameEnd ||
    io.in.bits.data(31, 0) =/= "h0570667a".U ||
    metadata(3, 0) =/= 0.U ||
    io.in.bits.data(95, 84) =/= ReversibleMode.U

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
    when(invalid) {
      outValidReg := false.B
      errorValidReg := true.B
    }.otherwise {
      outReg.sourceItemCount := sourceItemCount
      outValidReg := true.B
    }
  }
}

object EmitZfpHeaderParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpHeaderParser,
    Array("--target-dir", "build/zfp_header_parser")
  )
}
