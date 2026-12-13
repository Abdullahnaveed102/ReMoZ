/*
 * ReMoZ | coding | FixedWidthDenseSideFrameUnpacker
 *
 * - Input: in (FixedWidthDenseSideStoredFrame).
 * - Outputs: out (DenseSideStoredFrame), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Validating inverse of [[FixedWidthDenseSideFramePacker]].
  *
  * The unpacker reconstructs the canonical vector record and rejects count,
  * cardinality, payload-padding, bitmap-padding, or side-padding corruption
  * before exposing output. Dense symbol zero has no special meaning here; the
  * explicit bitmap remains the generic source of side-stream cardinality.
  */
class FixedWidthDenseSideFrameUnpacker(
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

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new FixedWidthDenseSideStoredFrame(
      denseBits,
      sideBits,
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    )))
    val out = Decoupled(new DenseSideStoredFrame(
      denseBits,
      sideBits,
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    ))
    val error = Valid(StreamStatus())
  })

  val unpackedDense = Wire(Vec(maxDenseItems, UInt(denseBits.W)))
  for (index <- 0 until maxDenseItems) {
    unpackedDense(index) :=
      (io.in.bits.densePayload >> (index * denseBits))(denseBits - 1, 0)
  }

  val denseCountValid = io.in.bits.denseCount =/= 0.U &&
    io.in.bits.denseCount <= maxDenseItems.U
  val sideCountValid = io.in.bits.sideCount <= maxSideItems.U &&
    io.in.bits.sideCount <= io.in.bits.denseCount
  val derivedSideCount = PopCount((0 until maxDenseItems).map { index =>
    index.U < io.in.bits.denseCount && io.in.bits.denseNeedsSide(index)
  })
  val densePaddingCanonical = (0 until maxDenseItems).map { index =>
    index.U < io.in.bits.denseCount ||
      (unpackedDense(index) === 0.U &&
        !io.in.bits.denseNeedsSide(index))
  }.reduce(_ && _)
  val sidePaddingCanonical = (0 until maxSideItems).map { index =>
    index.U < io.in.bits.sideCount || io.in.bits.sideData(index) === 0.U
  }.reduce(_ && _)
  val inputValid = denseCountValid && sideCountValid &&
    derivedSideCount === io.in.bits.sideCount &&
    densePaddingCanonical && sidePaddingCanonical

  io.out.valid := io.in.valid && inputValid
  io.out.bits.frameId := io.in.bits.frameId
  io.out.bits.denseCount := io.in.bits.denseCount
  io.out.bits.sideCount := io.in.bits.sideCount
  io.out.bits.metadata := io.in.bits.metadata
  for (index <- 0 until maxDenseItems) {
    val used = index.U < io.in.bits.denseCount
    io.out.bits.denseData(index) := Mux(used, unpackedDense(index), 0.U)
    io.out.bits.denseNeedsSide(index) :=
      used && io.in.bits.denseNeedsSide(index)
  }
  for (index <- 0 until maxSideItems) {
    io.out.bits.sideData(index) := Mux(
      index.U < io.in.bits.sideCount,
      io.in.bits.sideData(index),
      0.U
    )
  }

  io.in.ready := Mux(io.in.valid && inputValid, io.out.ready, true.B)
  io.error.valid := io.in.fire && !inputValid
  io.error.bits := StreamStatus.MalformedStream
}

/** Emits a representative seven-bit dense/UInt16-side unpacker. */
object EmitFixedWidthDenseSideFrameUnpacker7x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FixedWidthDenseSideFrameUnpacker(7, 16, 64, 64, metadataBits = 39),
    Array("--target-dir", "build/fixed_width_dense_side_frame_unpacker_7x16")
  )
}
