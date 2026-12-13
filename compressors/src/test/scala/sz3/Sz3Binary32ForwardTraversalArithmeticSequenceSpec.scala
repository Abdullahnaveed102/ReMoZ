/*
 * ReMoZ | sz3 | Sz3Binary32ForwardTraversalArithmeticSequenceSpec
 *
 * - Preserve the current source value across raw fallbacks.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorFlags
import modularhwcomp.pipelines.sz3.Sz3Binary32TraversalOracle
import modularhwcomp.protocol.{StreamStatus, Sz3InterpolationKind}
import org.scalatest.flatspec.AnyFlatSpec

/** Back-to-back frame-sequence regression for the binary32 arithmetic boundary. */
class Sz3Binary32ForwardTraversalArithmeticSequenceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  it should "preserve the current source value across raw fallbacks" in {
    test(new Sz3Binary32ForwardTraversalArithmetic(maxSamples = 8))
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0", "--output-split-cfuncs", "0"))
      )) { dut =>
        dut.clock.setTimeout(0)
        val bits = Sz3Binary32TraversalOracle.bits _
        val bound = bits(0.25f)
        val samples = Vector(
          bits(2.0f), bits(3.25f), bits(-1.5f), bits(9.0f),
          0x7fc12345L, 0x00000001L)
        val reference = Sz3Binary32TraversalOracle(samples, bound)
        val visits = Sz3Binary32TraversalOracle.visits(samples.size)
        val reconstructed = Array.fill(samples.size)(0L)

        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.cfg.bits.frameId.poke(140.U)
        dut.io.cfg.bits.absErrorBound.poke(bound.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        visits.zipWithIndex.foreach { case (visit, ordinal) =>
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.io.in.bits.visit.frameId.poke(140.U)
          dut.io.in.bits.visit.visitOrdinal.poke(ordinal.U)
          dut.io.in.bits.visit.currentIndex.poke(visit.current.U)
          dut.io.in.bits.visit.firstIndex.poke(visit.first.U)
          dut.io.in.bits.visit.secondIndex.poke(visit.second.U)
          dut.io.in.bits.visit.kind.poke((visit.kind match {
            case 0 => Sz3InterpolationKind.Zero
            case 1 => Sz3InterpolationKind.Linear
            case 2 => Sz3InterpolationKind.CopyLeft
            case 3 => Sz3InterpolationKind.LinearExtrapolate
          }))
          dut.io.in.bits.visit.level.poke(0.U)
          dut.io.in.bits.visit.stride.poke(0.U)
          dut.io.in.bits.visit.frameStart.poke((ordinal == 0).B)
          dut.io.in.bits.visit.frameEnd.poke((ordinal + 1 == visits.size).B)
          dut.io.in.bits.originalValue.poke(samples(visit.current).U)
          dut.io.in.bits.firstValue.poke(
            (if (visit.kind == 0) 0L else reconstructed(visit.first)).U)
          dut.io.in.bits.secondValue.poke(
            (if (visit.kind == 1 || visit.kind == 3)
              reconstructed(visit.second) else 0L).U)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)
          var cycles = 0
          while (!dut.io.out.valid.peek().litToBoolean && cycles < 1000) {
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 1000)
          dut.io.out.bits.quantIndex.expect(reference.indices(ordinal).U)
          dut.io.out.bits.reconstructedValue.expect(
            reference.reconstructed(visit.current).U)
          if (reference.indices(ordinal) == 0) {
            dut.io.out.bits.unpredictable.expect(true.B)
            dut.io.out.bits.unpredictableValue.expect(samples(visit.current).U)
          } else {
            dut.io.out.bits.unpredictable.expect(false.B)
            dut.io.out.bits.unpredictableValue.expect(0.U)
          }
          reconstructed(visit.current) = reference.reconstructed(visit.current)
          dut.clock.step()
        }
      }
  }
}
