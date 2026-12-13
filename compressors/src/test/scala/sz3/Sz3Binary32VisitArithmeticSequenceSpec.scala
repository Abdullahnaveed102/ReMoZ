/*
 * ReMoZ | sz3 | Sz3Binary32VisitArithmeticSequenceSpec
 *
 * - Do not duplicate raw values when all three result sinks advance.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.VerilatorFlags
import modularhwcomp.pipelines.sz3.Sz3Binary32TraversalOracle
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

private class Sz3Binary32VisitArithmeticHarness(maxSamples: Int)
    extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3IntQuantizerConfig))
    val in = Flipped(Decoupled(new Sz3InterpolationOperands(maxSamples)))
    val index = Decoupled(new Sz3QuantizationIndex)
    val raw = Decoupled(new Sz3UnpredictableValue)
    val write = Decoupled(new Sz3ReconstructedWrite(maxSamples))
  })
  private val adapter = Module(new Sz3VisitFeedbackAdapter(maxSamples))
  private val arithmetic =
    Module(new Sz3Binary32ForwardTraversalArithmetic(maxSamples))
  private val splitter = Module(new Sz3QuantizedSampleSplitter)
  adapter.io.in <> io.in
  arithmetic.io.cfg <> io.cfg
  arithmetic.io.in <> adapter.io.operands
  splitter.io.in <> arithmetic.io.out
  adapter.io.feedback <> splitter.io.feedback
  io.index <> splitter.io.index
  io.raw <> splitter.io.unpredictable
  io.write <> adapter.io.write
}

/** Regression for the reservation/splitter shell around binary32 arithmetic. */
class Sz3Binary32VisitArithmeticSequenceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  it should "not duplicate raw values when all three result sinks advance" in {
    test(new Sz3Binary32VisitArithmeticHarness(8)).withAnnotations(Seq(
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
      dut.io.index.ready.poke(true.B)
      dut.io.raw.ready.poke(true.B)
      dut.io.write.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.bits.frameId.poke(150.U)
      dut.io.cfg.bits.absErrorBound.poke(bound.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var nextInput = 0
      var dense = 0
      var raw = 0
      var writes = 0
      var cycles = 0
      while (writes < visits.size && cycles < 30000) {
        dut.io.in.valid.poke((nextInput < visits.size).B)
        if (nextInput < visits.size) {
          val visit = visits(nextInput)
          dut.io.in.bits.visit.frameId.poke(150.U)
          dut.io.in.bits.visit.visitOrdinal.poke(nextInput.U)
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
          dut.io.in.bits.visit.frameStart.poke((nextInput == 0).B)
          dut.io.in.bits.visit.frameEnd.poke((nextInput + 1 == visits.size).B)
          dut.io.in.bits.originalValue.poke(samples(visit.current).U)
          dut.io.in.bits.firstValue.poke(
            (if (visit.kind == 0) 0L else reconstructed(visit.first)).U)
          dut.io.in.bits.secondValue.poke(
            (if (visit.kind == 1 || visit.kind == 3)
              reconstructed(visit.second) else 0L).U)
        }
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val indexFire = dut.io.index.valid.peek().litToBoolean
        val rawFire = dut.io.raw.valid.peek().litToBoolean
        val writeFire = dut.io.write.valid.peek().litToBoolean
        if (indexFire) {
          dut.io.index.bits.quantIndex.expect(reference.indices(dense).U)
          dense += 1
        }
        if (rawFire) {
          dut.io.raw.bits.value.expect(reference.raw(raw).U)
          raw += 1
        }
        if (writeFire) {
          val visit = visits(writes)
          dut.io.write.bits.sampleIndex.expect(visit.current.U)
          dut.io.write.bits.value.expect(reference.reconstructed(visit.current).U)
          reconstructed(visit.current) = reference.reconstructed(visit.current)
          writes += 1
        }
        dut.clock.step()
        if (inFire) nextInput += 1
        cycles += 1
      }
      assert(cycles < 30000)
      assert(dense == visits.size && raw == reference.raw.size)
    }
  }
}
