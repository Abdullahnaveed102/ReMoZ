/*
 * ReMoZ | zfp | ZfpPrecisionMetadataStripper
 *
 * - Input: in (ZfpInt32PrecisionBlock).
 * - Output: out (ZfpInt32MappedBlock).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ZfpInt32MappedBlock, ZfpInt32PrecisionBlock}

/**
  * Removes consumed precision metadata from reconstructed mapped coefficients.
  *
  * Keeping this boundary explicit lets the prefix/bit-plane inverse remain
  * format-aware while the negabinary unmapper stays reusable and accepts only
  * its semantic mapped-coefficient domain.
  */
class ZfpPrecisionMetadataStripper extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32PrecisionBlock))
    val out = Decoupled(new ZfpInt32MappedBlock)
  })

  io.out.valid             := io.in.valid
  io.out.bits.tag          := io.in.bits.tag
  io.out.bits.coefficients := io.in.bits.coefficients
  io.in.ready              := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= 4.U,
      "ZfpPrecisionMetadataStripper: itemCount must be between one and four")
    assert(io.in.bits.precision >= 1.U && io.in.bits.precision <= 32.U,
      "ZfpPrecisionMetadataStripper: precision must be between one and 32")
  }
}

object EmitZfpPrecisionMetadataStripper extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpPrecisionMetadataStripper,
    Array("--target-dir", "build/zfp_precision_metadata_stripper")
  )
}
