/*
 * ReMoZ | zfp | ZfpReversiblePrecisionDetector
 *
 * - Input: in (ZfpInt32MappedBlock).
 * - Output: out (ZfpInt32PrecisionBlock).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ZfpInt32MappedBlock, ZfpInt32PrecisionBlock}

/**
  * Finds the reversible zfp precision for four mapped uint32 coefficients.
  *
  * The reference definition is `32 - trailingZeros(orReduce(coefficients))`,
  * not the usual highest-set-bit width. Consequently bit 31 alone needs one
  * plane and bit zero needs all 32 planes. An all-zero block is promoted from
  * raw precision zero to the format's required minimum precision one.
  */
class ZfpReversiblePrecisionDetector extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32MappedBlock))
    val out = Decoupled(new ZfpInt32PrecisionBlock)
  })

  val coefficientOr = io.in.bits.coefficients.reduce(_ | _)
  val trailingZeros = PriorityEncoder(coefficientOr)
  val trailingZerosExtended = Cat(0.U(1.W), trailingZeros)
  val precision = Mux(
    coefficientOr === 0.U,
    1.U(6.W),
    32.U(6.W) - trailingZerosExtended
  )

  io.out.valid             := io.in.valid
  io.out.bits.tag          := io.in.bits.tag
  io.out.bits.coefficients := io.in.bits.coefficients
  io.out.bits.precision    := precision
  io.in.ready              := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= 4.U,
      "ZfpReversiblePrecisionDetector: itemCount must be between one and four")
  }
}

object EmitZfpReversiblePrecisionDetector extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpReversiblePrecisionDetector,
    Array("--target-dir", "build/zfp_reversible_precision_detector")
  )
}
