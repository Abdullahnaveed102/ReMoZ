/*
 * ReMoZ | zfp | ZfpNegabinaryMapper
 *
 * - Input: in (ZfpInt32LiftedBlock).
 * - Output: out (ZfpInt32MappedBlock).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ZfpInt32LiftedBlock, ZfpInt32MappedBlock}

/**
  * Maps four signed coefficient bit patterns into zfp negabinary coding words.
  *
  * Lane order is identity for the 1D four-value codec. Each lane implements the
  * reference expression `((uint32_t)x + 0xaaaaaaaa) ^ 0xaaaaaaaa`; the explicit
  * 32-bit intermediate preserves modulo-2^32 overflow.
  */
class ZfpNegabinaryMapper extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32LiftedBlock))
    val out = Decoupled(new ZfpInt32MappedBlock)
  })

  private val negabinaryMask = "haaaaaaaa".U(32.W)

  io.out.valid    := io.in.valid
  io.out.bits.tag := io.in.bits.tag
  io.in.ready     := io.out.ready

  for (lane <- 0 until 4) {
    val biased = Wire(UInt(32.W))
    biased := io.in.bits.coefficients(lane) + negabinaryMask
    io.out.bits.coefficients(lane) := biased ^ negabinaryMask
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= 4.U,
      "ZfpNegabinaryMapper: itemCount must be between one and four")
  }
}

object EmitZfpNegabinaryMapper extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpNegabinaryMapper,
    Array("--target-dir", "build/zfp_negabinary_mapper")
  )
}
