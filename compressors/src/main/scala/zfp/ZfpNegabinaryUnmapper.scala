/*
 * ReMoZ | zfp | ZfpNegabinaryUnmapper
 *
 * - Input: in (ZfpInt32MappedBlock).
 * - Output: out (ZfpInt32LiftedBlock).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ZfpInt32LiftedBlock, ZfpInt32MappedBlock}

/**
  * Restores signed coefficient bit patterns from zfp negabinary coding words.
  *
  * This is the exact identity-order inverse `(u ^ 0xaaaaaaaa) - 0xaaaaaaaa`.
  * The result is retained as a raw 32-bit two's-complement pattern for the
  * inverse reversible lift.
  */
class ZfpNegabinaryUnmapper extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32MappedBlock))
    val out = Decoupled(new ZfpInt32LiftedBlock)
  })

  private val negabinaryMask = "haaaaaaaa".U(32.W)

  io.out.valid    := io.in.valid
  io.out.bits.tag := io.in.bits.tag
  io.in.ready     := io.out.ready

  for (lane <- 0 until 4) {
    val unmasked = io.in.bits.coefficients(lane) ^ negabinaryMask
    val restored = Wire(UInt(32.W))
    restored := unmasked - negabinaryMask
    io.out.bits.coefficients(lane) := restored
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= 4.U,
      "ZfpNegabinaryUnmapper: itemCount must be between one and four")
  }
}

object EmitZfpNegabinaryUnmapper extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpNegabinaryUnmapper,
    Array("--target-dir", "build/zfp_negabinary_unmapper")
  )
}
