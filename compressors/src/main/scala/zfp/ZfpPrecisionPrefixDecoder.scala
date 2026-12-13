/*
 * ReMoZ | zfp | ZfpPrecisionPrefixDecoder
 *
 * - Input: in (ZfpInt32PrefixedBlock).
 * - Output: out (ZfpInt32PrecisionBlock).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ZfpInt32PrecisionBlock, ZfpInt32PrefixedBlock}

/**
  * Decodes zfp's five-bit prefix to reversible precision `code + 1`.
  *
  * Every five-bit value is legal for int32 and maps exactly to precision 1..32.
  * Only the precision field changes here. The coefficients and block tag
  * pass through together, even when the inverse pipeline stalls.
  */
class ZfpPrecisionPrefixDecoder extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32PrefixedBlock))
    val out = Decoupled(new ZfpInt32PrecisionBlock)
  })

  val precision = Cat(0.U(1.W), io.in.bits.precisionCode) + 1.U

  io.out.valid             := io.in.valid
  io.out.bits.tag          := io.in.bits.tag
  io.out.bits.coefficients := io.in.bits.coefficients
  io.out.bits.precision    := precision
  io.in.ready              := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= 4.U,
      "ZfpPrecisionPrefixDecoder: itemCount must be between one and four")
  }
}

object EmitZfpPrecisionPrefixDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpPrecisionPrefixDecoder,
    Array("--target-dir", "build/zfp_precision_prefix_decoder")
  )
}
