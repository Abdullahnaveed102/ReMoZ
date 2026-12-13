/*
 * ReMoZ | adapters | FramedFloatingDomainBoundary
 *
 * Shared exact predicates and canonical-record checks for the framed boundary.
 * - Methods: requireLanes, isFiniteNormal, assertCanonicalSource.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.{FloatingDomainSplitBeat, SampleBeat}

/** Shared exact predicates and canonical-record checks for the framed boundary. */
private[adapters] object FramedFloatingDomainBoundary {
  def requireLanes(lanes: Int): Unit =
    require(lanes >= 1, "framed floating-domain lanes must be positive")

  def isFiniteNormal(
      storedBits: UInt,
      parameters: FloatingStoredPatternClassifier.Parameters
  ): Bool = {
    val exponent = storedBits(
      parameters.fractionBits + parameters.exponentBits - 1,
      parameters.fractionBits
    )
    exponent.orR && !exponent.andR
  }

  def assertCanonicalSource(beat: SampleBeat, lanes: Int): Unit = {
    when(beat.nSamples < 1.U || beat.nSamples > lanes.U) {
      assert(false.B, "floating-domain splitter nSamples must be in [1, lanes]")
    }
    for (lane <- 0 until lanes) {
      when(lane.U >= beat.nSamples) {
        assert(
          beat.samples(lane) === 0.U,
          "floating-domain splitter inactive input lanes must be canonical zero"
        )
      }
    }
  }

  def assertCanonicalSplit(
      beat: FloatingDomainSplitBeat,
      lanes: Int,
      parameters: FloatingStoredPatternClassifier.Parameters
  ): Unit = {
    when(beat.nSamples < 1.U || beat.nSamples > lanes.U) {
      assert(false.B, "floating-domain joiner nSamples must be in [1, lanes]")
    }
    for (lane <- 0 until lanes) {
      val active = lane.U < beat.nSamples
      val bypass = beat.bypassMask(lane)
      when(active) {
        when(bypass) {
          assert(
            beat.finiteNormalBits(lane) === 0.U,
            "bypassed floating lane must have canonical-zero finite payload"
          )
          assert(
            !isFiniteNormal(beat.bypassBits(lane), parameters),
            "bypassed floating lane must contain a non-finite-normal pattern"
          )
        }.otherwise {
          assert(
            beat.bypassBits(lane) === 0.U,
            "finite-normal floating lane must have canonical-zero bypass payload"
          )
          assert(
            isFiniteNormal(beat.finiteNormalBits(lane), parameters),
            "finite-normal lane must contain a finite-normal stored pattern"
          )
        }
      }.otherwise {
        assert(
          !bypass && beat.finiteNormalBits(lane) === 0.U &&
            beat.bypassBits(lane) === 0.U,
          "inactive floating-domain lanes and mask bits must be canonical zero"
        )
      }
    }
  }
}

/**
  * Stateless exact partition of framed floating stored patterns.
  *
  * Finite-normal patterns remain in their source lanes. Signed zeros,
  * subnormals, infinities, and every NaN sign/payload pattern are copied to the
  * same-lane side bypass and identified by `bypassMask`. Counts and frame
  * markers are preserved. This module performs classification and routing
  * only; it implements no arithmetic, rounding, canonicalization, or loss.
  */
class FramedFloatingDomainSplitter(
    val scalarFormat: ScalarFormat,
    val lanes: Int
) extends Module {
  private val selected =
    FloatingStoredPatternClassifier.requireParameters(scalarFormat)
  FramedFloatingDomainBoundary.requireLanes(lanes)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(lanes, selected.width)))
    val out = Decoupled(new FloatingDomainSplitBeat(scalarFormat, lanes))
  })

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.nSamples := io.in.bits.nSamples
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd

  val bypassMask = Wire(Vec(lanes, Bool()))
  for (lane <- 0 until lanes) {
    val active = lane.U < io.in.bits.nSamples
    val normal = FramedFloatingDomainBoundary.isFiniteNormal(
      io.in.bits.samples(lane), selected)
    bypassMask(lane) := active && !normal
    io.out.bits.finiteNormalBits(lane) := Mux(
      active && normal, io.in.bits.samples(lane), 0.U)
    io.out.bits.bypassBits(lane) := Mux(
      active && !normal, io.in.bits.samples(lane), 0.U)
  }
  io.out.bits.bypassMask := bypassMask.asUInt

  when(io.in.fire) {
    FramedFloatingDomainBoundary.assertCanonicalSource(io.in.bits, lanes)
  }
}

/**
  * Stateless exact merge of a canonical framed floating-domain record.
  *
  * The joiner verifies that clear-mask lanes contain only finite normals and
  * set-mask lanes contain only exact bypass patterns, then restores the active
  * source positions. A later bounded-lossy stage may replace finite-normal
  * payloads, but it must retain this record invariant before joining.
  */
class FramedFloatingDomainJoiner(
    val scalarFormat: ScalarFormat,
    val lanes: Int
) extends Module {
  private val selected =
    FloatingStoredPatternClassifier.requireParameters(scalarFormat)
  FramedFloatingDomainBoundary.requireLanes(lanes)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new FloatingDomainSplitBeat(scalarFormat, lanes)))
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
      Mux(
        io.in.bits.bypassMask(lane),
        io.in.bits.bypassBits(lane),
        io.in.bits.finiteNormalBits(lane)
      ),
      0.U
    )
  }

  when(io.in.fire) {
    FramedFloatingDomainBoundary.assertCanonicalSplit(
      io.in.bits, lanes, selected)
  }
}

object EmitFramedFloatingDomainSplitterBinary16Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedFloatingDomainSplitter(ScalarFormat.binary16, lanes = 4),
    Array("--target-dir", "build/framed_floating_domain_splitter_binary16_lanes4")
  )
}

object EmitFramedFloatingDomainJoinerBinary16Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedFloatingDomainJoiner(ScalarFormat.binary16, lanes = 4),
    Array("--target-dir", "build/framed_floating_domain_joiner_binary16_lanes4")
  )
}

object EmitFramedFloatingDomainSplitterBFloat16Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedFloatingDomainSplitter(ScalarFormat.BFloat16, lanes = 4),
    Array("--target-dir", "build/framed_floating_domain_splitter_bfloat16_lanes4")
  )
}

object EmitFramedFloatingDomainJoinerBFloat16Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedFloatingDomainJoiner(ScalarFormat.BFloat16, lanes = 4),
    Array("--target-dir", "build/framed_floating_domain_joiner_bfloat16_lanes4")
  )
}

object EmitFramedFloatingDomainSplitterBinary32Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedFloatingDomainSplitter(ScalarFormat.binary32, lanes = 4),
    Array("--target-dir", "build/framed_floating_domain_splitter_binary32_lanes4")
  )
}

object EmitFramedFloatingDomainJoinerBinary32Lanes4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedFloatingDomainJoiner(ScalarFormat.binary32, lanes = 4),
    Array("--target-dir", "build/framed_floating_domain_joiner_binary32_lanes4")
  )
}
