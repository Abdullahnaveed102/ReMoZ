/*
 * ReMoZ | zfp | ZfpInverseReversibleLorenzoTransform
 *
 * - Input: in (ZfpInt32LiftedBlock).
 * - Output: out (ZfpInt32SpatialBlock).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ZfpInt32LiftedBlock, ZfpInt32SpatialBlock}

/**
  * Exact inverse of ZfpReversibleLorenzoTransform.
  *
  * The additions are ordered exactly as in the reference C inverse:
  *
  *   w += z
  *   z += y; w += z
  *   y += x; z += y; w += z
  *
  * Every intermediate wraps modulo 2^32.  The output remains padded until
  * ZfpBlockExpander uses `tag.itemCount` to discard non-source lanes.
  */
class ZfpInverseReversibleLorenzoTransform extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32LiftedBlock))
    val out = Decoupled(new ZfpInt32SpatialBlock)
  })

  val x = io.in.bits.coefficients(0)
  val y = io.in.bits.coefficients(1)
  val z = io.in.bits.coefficients(2)
  val w = io.in.bits.coefficients(3)

  val w1 = Wire(UInt(32.W)); w1 := w + z
  val z1 = Wire(UInt(32.W)); z1 := z + y
  val w2 = Wire(UInt(32.W)); w2 := w1 + z1
  val y1 = Wire(UInt(32.W)); y1 := y + x
  val z2 = Wire(UInt(32.W)); z2 := z1 + y1
  val w3 = Wire(UInt(32.W)); w3 := w2 + z2

  io.out.valid          := io.in.valid
  io.out.bits.tag       := io.in.bits.tag
  io.out.bits.values(0) := x
  io.out.bits.values(1) := y1
  io.out.bits.values(2) := z2
  io.out.bits.values(3) := w3
  io.in.ready           := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= 4.U,
      "ZfpInverseReversibleLorenzoTransform: itemCount must be between one and four")
  }
}

object EmitZfpInverseReversibleLorenzoTransform extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpInverseReversibleLorenzoTransform,
    Array("--target-dir", "build/zfp_inverse_reversible_lorenzo_transform")
  )
}
