/*
 * ReMoZ | adapters | FramedFloatingSortableKey
 *
 * Exact floating stored-bit/sortable-key conversion at the canonical framed sample
 * boundary.
 * - Methods: requireLanes, assertCanonicalInput.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.SampleBeat

/**
  * Exact floating stored-bit/sortable-key conversion at the canonical framed
  * sample boundary.
  *
  * Active samples are the contiguous low-index prefix selected by `nSamples`.
  * Inactive input lanes are required to contain canonical zero and inactive
  * output lanes are forced to zero.  The explicit mask is essential: the
  * sortable-key image of floating +0 is not key zero, and decoding key zero is
  * not source zero.  These wrappers preserve beat markers and counts exactly;
  * frame sequencing and configured frame length remain the responsibility of
  * `FramedSampleGuard`.
  *
  * Like the scalar adapters, these modules perform no floating-point
  * arithmetic, rounding, comparison, NaN canonicalization, or lossy transform.
  */
private[adapters] object FramedFloatingSortableKey {
  def requireLanes(lanes: Int): Unit =
    require(lanes >= 1, "framed floating sortable-key lanes must be positive")

  def assertCanonicalInput(beat: SampleBeat, lanes: Int): Unit = {
    when(beat.nSamples < 1.U || beat.nSamples > lanes.U) {
      assert(false.B, "framed sortable-key nSamples must be in [1, lanes]")
    }
    for (lane <- 0 until lanes) {
      when(lane.U >= beat.nSamples) {
        assert(
          beat.samples(lane) === 0.U,
          "framed sortable-key inactive input lanes must be canonical zero"
        )
      }
    }
  }
}

/** Stateless, one-for-one framed stored-bit to sortable-key adapter. */
class FramedFloatingSortableKeyEncoder(
    val scalarFormat: ScalarFormat,
    val lanes: Int
) extends Module {
  private val selected = FloatingSortableKey.requireParameters(scalarFormat)
  FramedFloatingSortableKey.requireLanes(lanes)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(lanes, selected.width)))
    val out = Decoupled(new SampleBeat(lanes, selected.width))
  })

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.nSamples := io.in.bits.nSamples
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd
  for (lane <- 0 until lanes) {
    val active = lane.U < io.in.bits.nSamples
    io.out.bits.samples(lane) := Mux(
      active,
      FloatingSortableKey.encodeUInt(io.in.bits.samples(lane), selected.width),
      0.U
    )
  }

  when(io.in.fire) {
    FramedFloatingSortableKey.assertCanonicalInput(io.in.bits, lanes)
  }
}

/** Stateless exact framed inverse of [[FramedFloatingSortableKeyEncoder]]. */
class FramedFloatingSortableKeyDecoder(
    val scalarFormat: ScalarFormat,
    val lanes: Int
) extends Module {
  private val selected = FloatingSortableKey.requireParameters(scalarFormat)
  FramedFloatingSortableKey.requireLanes(lanes)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(lanes, selected.width)))
    val out = Decoupled(new SampleBeat(lanes, selected.width))
  })

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.nSamples := io.in.bits.nSamples
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd
  for (lane <- 0 until lanes) {
    val active = lane.U < io.in.bits.nSamples
    io.out.bits.samples(lane) := Mux(
      active,
      FloatingSortableKey.decodeUInt(io.in.bits.samples(lane), selected.width),
      0.U
    )
  }

  when(io.in.fire) {
    FramedFloatingSortableKey.assertCanonicalInput(io.in.bits, lanes)
  }
}

object EmitFramedFloatingSortableKeyEncoderBinary16Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedFloatingSortableKeyEncoder(ScalarFormat.binary16, lanes = 4),
    Array(
      "--target-dir",
      "build/framed_floating_sortable_key_encoder_binary16_lanes4"
    )
  )
}

object EmitFramedFloatingSortableKeyDecoderBinary16Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedFloatingSortableKeyDecoder(ScalarFormat.binary16, lanes = 4),
    Array(
      "--target-dir",
      "build/framed_floating_sortable_key_decoder_binary16_lanes4"
    )
  )
}

object EmitFramedFloatingSortableKeyEncoderBinary32Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedFloatingSortableKeyEncoder(ScalarFormat.binary32, lanes = 4),
    Array(
      "--target-dir",
      "build/framed_floating_sortable_key_encoder_binary32_lanes4"
    )
  )
}

object EmitFramedFloatingSortableKeyDecoderBinary32Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedFloatingSortableKeyDecoder(ScalarFormat.binary32, lanes = 4),
    Array(
      "--target-dir",
      "build/framed_floating_sortable_key_decoder_binary32_lanes4"
    )
  )
}
