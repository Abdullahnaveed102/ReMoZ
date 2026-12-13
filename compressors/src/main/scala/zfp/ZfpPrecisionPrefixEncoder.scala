/*
 * ReMoZ | zfp | ZfpPrecisionPrefixEncoder
 *
 * - Input: in (ZfpInt32PrecisionBlock).
 * - Output: out (ZfpInt32PrefixedBlock).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ZfpInt32PrecisionBlock, ZfpInt32PrefixedBlock}

/**
  * Converts reversible precision 1..32 to zfp's five-bit `precision - 1` field.
  *
  * Coefficients remain attached so the following embedded bit-plane encoder can
  * consume one self-contained block record. The field is not serialized here;
  * physical LSB-first bitstream placement belongs to the later reservoir stage.
  */
class ZfpPrecisionPrefixEncoder extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32PrecisionBlock))
    val out = Decoupled(new ZfpInt32PrefixedBlock)
  })

  val precisionCode = Wire(UInt(5.W))
  precisionCode := io.in.bits.precision - 1.U

  io.out.valid                := io.in.valid
  io.out.bits.tag             := io.in.bits.tag
  io.out.bits.coefficients    := io.in.bits.coefficients
  io.out.bits.precisionCode   := precisionCode
  io.in.ready                 := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= 4.U,
      "ZfpPrecisionPrefixEncoder: itemCount must be between one and four")
    assert(io.in.bits.precision >= 1.U && io.in.bits.precision <= 32.U,
      "ZfpPrecisionPrefixEncoder: precision must be between one and 32")
  }
}

object EmitZfpPrecisionPrefixEncoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpPrecisionPrefixEncoder,
    Array("--target-dir", "build/zfp_precision_prefix_encoder")
  )
}
