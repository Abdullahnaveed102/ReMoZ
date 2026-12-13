/*
 * ReMoZ | coding | FixedWidthDenseSideFramePacker
 *
 * - Input: in (DenseSideStoredFrame).
 * - Outputs: out (FixedWidthDenseSideStoredFrame), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Packs a canonical bounded dense/side record into a fixed-width payload.
  *
  * Dense symbols are concatenated LSB-first at their elaborated width while
  * the ordered side values and opaque metadata remain unchanged. This module
  * deliberately has no knowledge of escape symbols or compressor families;
  * it preserves the explicit `needsSide` bitmap so any dense/side producer can
  * use the same internal coding boundary.
  *
  * A malformed input record is consumed and reported without releasing a
  * partial packed record. Output remains stable through backpressure under the
  * normal Decoupled requirement that an upstream valid input is held stable.
  */
class FixedWidthDenseSideFramePacker(
    val denseBits: Int,
    val sideBits: Int,
    val maxDenseItems: Int,
    val maxSideItems: Int,
    val frameIdBits: Int = 16,
    val metadataBits: Int = 32
) extends Module {
  require(denseBits >= 1)
  require(sideBits >= 1)
  require(maxDenseItems >= 1)
  require(maxSideItems >= 1 && maxSideItems <= maxDenseItems)
  require(frameIdBits >= 1)
  require(metadataBits >= 1)

  private val payloadBits = maxDenseItems * denseBits

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new DenseSideStoredFrame(
      denseBits,
      sideBits,
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    )))
    val out = Decoupled(new FixedWidthDenseSideStoredFrame(
      denseBits,
      sideBits,
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    ))
    val error = Valid(StreamStatus())
  })

  val denseCountValid = io.in.bits.denseCount =/= 0.U &&
    io.in.bits.denseCount <= maxDenseItems.U
  val sideCountValid = io.in.bits.sideCount <= maxSideItems.U &&
    io.in.bits.sideCount <= io.in.bits.denseCount
  val derivedSideCount = PopCount((0 until maxDenseItems).map { index =>
    index.U < io.in.bits.denseCount && io.in.bits.denseNeedsSide(index)
  })
  val densePaddingCanonical = (0 until maxDenseItems).map { index =>
    index.U < io.in.bits.denseCount ||
      (io.in.bits.denseData(index) === 0.U &&
        !io.in.bits.denseNeedsSide(index))
  }.reduce(_ && _)
  val sidePaddingCanonical = (0 until maxSideItems).map { index =>
    index.U < io.in.bits.sideCount || io.in.bits.sideData(index) === 0.U
  }.reduce(_ && _)
  val inputValid = denseCountValid && sideCountValid &&
    derivedSideCount === io.in.bits.sideCount &&
    densePaddingCanonical && sidePaddingCanonical

  val packedTerms = Wire(Vec(maxDenseItems, UInt(payloadBits.W)))
  val needsSideBits = Wire(Vec(maxDenseItems, Bool()))
  for (index <- 0 until maxDenseItems) {
    val used = index.U < io.in.bits.denseCount
    packedTerms(index) := Mux(
      used,
      io.in.bits.denseData(index) << (index * denseBits),
      0.U
    )
    needsSideBits(index) := used && io.in.bits.denseNeedsSide(index)
  }

  io.out.valid := io.in.valid && inputValid
  io.out.bits.frameId := io.in.bits.frameId
  io.out.bits.denseCount := io.in.bits.denseCount
  io.out.bits.sideCount := io.in.bits.sideCount
  io.out.bits.metadata := io.in.bits.metadata
  io.out.bits.densePayload := packedTerms.reduce(_ | _)
  io.out.bits.denseNeedsSide := needsSideBits.asUInt
  for (index <- 0 until maxSideItems) {
    io.out.bits.sideData(index) := Mux(
      index.U < io.in.bits.sideCount,
      io.in.bits.sideData(index),
      0.U
    )
  }

  // Malformed records do not depend on downstream readiness because they do
  // not produce output. Canonical records retain normal Decoupled behavior.
  io.in.ready := Mux(io.in.valid && inputValid, io.out.ready, true.B)
  io.error.valid := io.in.fire && !inputValid
  io.error.bits := StreamStatus.ProtocolViolation
}

/** Emits a representative seven-bit dense/UInt16-side packer. */
object EmitFixedWidthDenseSideFramePacker7x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FixedWidthDenseSideFramePacker(7, 16, 64, 64, metadataBits = 39),
    Array("--target-dir", "build/fixed_width_dense_side_frame_packer_7x16")
  )
}
