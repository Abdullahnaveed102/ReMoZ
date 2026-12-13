/*
 * ReMoZ | zfp | ZfpReversibleLorenzoTransform
 *
 * - Input: in (ZfpInt32SpatialBlock).
 * - Output: out (ZfpInt32LiftedBlock).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ZfpInt32LiftedBlock, ZfpInt32SpatialBlock}

/**
  * zfp reversible 1D high-order Lorenzo transform for four int32 values.
  *
  * This is the exact Pascal-matrix lift used by the local simple core and the
  * upstream reversible codec:
  *
  *   w -= z; z -= y; y -= x
  *   w -= z; z -= y
  *   w -= z
  *
  * Each intermediate is explicitly narrowed to 32 bits, giving modulo-2^32
  * behavior even at signed overflow boundaries.  The combinational Decoupled
  * stage is fully stallable through ordinary ready/valid propagation.
  */
class ZfpReversibleLorenzoTransform extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32SpatialBlock))
    val out = Decoupled(new ZfpInt32LiftedBlock)
  })

  val x = io.in.bits.values(0)
  val y = io.in.bits.values(1)
  val z = io.in.bits.values(2)
  val w = io.in.bits.values(3)

  val w1 = Wire(UInt(32.W)); w1 := w - z
  val z1 = Wire(UInt(32.W)); z1 := z - y
  val y1 = Wire(UInt(32.W)); y1 := y - x
  val w2 = Wire(UInt(32.W)); w2 := w1 - z1
  val z2 = Wire(UInt(32.W)); z2 := z1 - y1
  val w3 = Wire(UInt(32.W)); w3 := w2 - z2

  io.out.valid                := io.in.valid
  io.out.bits.tag             := io.in.bits.tag
  io.out.bits.coefficients(0) := x
  io.out.bits.coefficients(1) := y1
  io.out.bits.coefficients(2) := z2
  io.out.bits.coefficients(3) := w3
  io.in.ready                 := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= 4.U,
      "ZfpReversibleLorenzoTransform: itemCount must be between one and four")
  }
}

object EmitZfpReversibleLorenzoTransform extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpReversibleLorenzoTransform,
    Array("--target-dir", "build/zfp_reversible_lorenzo_transform")
  )
}
