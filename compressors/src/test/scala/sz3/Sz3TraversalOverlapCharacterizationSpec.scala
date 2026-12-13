/*
 * ReMoZ | sz3 | Sz3TraversalOverlapCharacterizationSpec
 *
 * - Reduce a two-frame batch without changing results.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.{
  VerilatorBackendAnnotation,
  VerilatorFlags
}
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Quantifies the frame-level benefit of ping-pong inverse value storage.
  *
  * Two full unpredictable frames keep the reconstruction work deterministic:
  * every dense symbol is zero and therefore consumes one exact side value.
  * Both architectures use the same synchronous, pipelined, registered, and
  * prefetched recipe; only the dual-bank selector changes. Outputs and terminal
  * results are checked while the second frame is submitted as soon as cfg.ready
  * permits, so the recorded gap directly exposes compute/drain overlap.
  */
class Sz3TraversalOverlapCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the dual-bank SZ3 inverse traversal"

  private val Samples = 64
  private val FrameIds = Seq(610, 611)
  private val FrameValues = Seq(111, -222)

  private final case class Measurement(
      architecture: String,
      firstConfigCycle: Int,
      secondConfigCycle: Int,
      firstOutputEndCycle: Int,
      secondOutputEndCycle: Int,
      secondResultCycle: Int
  ) {
    val batchCycles: Int =
      secondResultCycle - firstConfigCycle + 1
    val configGapCycles: Int =
      secondConfigCycle - firstConfigCycle
  }

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def design(dualBank: Boolean) =
    new Sz3TraversalDecompressor(
      maxSamples = Samples,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = dualBank
    )

  private def measure(
      dut: Sz3TraversalDecompressor,
      architecture: String
  ): Measurement = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.index.valid.poke(false.B)
    dut.io.unpredictable.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)

    val configCycles = Array.fill(2)(-1)
    val outputEndCycles = Array.fill(2)(-1)
    val resultCycles = Array.fill(2)(-1)
    val observedResults = ArrayBuffer.empty[Int]

    var nextConfig = 0
    var activeInputFrame = -1
    var densePosition = 0
    var rawPosition = 0
    var outputFrame = 0
    var outputPosition = 0
    var cycle = 0

    while ((outputFrame < 2 || observedResults.size < 2) &&
        cycle < 20000) {
      val transferCycle = cycle + 1
      val offerConfig =
        nextConfig < 2 && activeInputFrame < 0
      dut.io.cfg.valid.poke(offerConfig.B)
      if (offerConfig) {
        dut.io.cfg.bits.frameId.poke(FrameIds(nextConfig).U)
        dut.io.cfg.bits.sampleCount.poke(Samples.U)
        dut.io.cfg.bits.absErrorBound.poke(1.U)
      }

      val offerDense = activeInputFrame >= 0 &&
        densePosition < Samples
      dut.io.index.valid.poke(offerDense.B)
      if (offerDense) {
        dut.io.index.bits.quantIndex.poke(0.U)
        dut.io.index.bits.frameStart.poke((densePosition == 0).B)
        dut.io.index.bits.frameEnd.poke(
          (densePosition == Samples - 1).B)
      }

      val offerRaw = activeInputFrame >= 0 &&
        rawPosition < Samples
      dut.io.unpredictable.valid.poke(offerRaw.B)
      if (offerRaw) {
        dut.io.unpredictable.bits.value.poke(
          bits(FrameValues(activeInputFrame)).U)
      }

      val configFire =
        offerConfig && dut.io.cfg.ready.peek().litToBoolean
      val denseFire =
        offerDense && dut.io.index.ready.peek().litToBoolean
      val rawFire =
        offerRaw &&
          dut.io.unpredictable.ready.peek().litToBoolean

      if (dut.io.out.valid.peek().litToBoolean) {
        assert(outputFrame < 2,
          s"$architecture emitted an extra output frame")
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.samples(0).expect(
          bits(FrameValues(outputFrame)).U)
        dut.io.out.bits.frameStart.expect(
          (outputPosition == 0).B)
        dut.io.out.bits.frameEnd.expect(
          (outputPosition == Samples - 1).B)
        if (outputPosition == Samples - 1) {
          outputEndCycles(outputFrame) = transferCycle
          outputFrame += 1
          outputPosition = 0
        } else {
          outputPosition += 1
        }
      }

      if (dut.io.result.valid.peek().litToBoolean) {
        val frameId = dut.io.result.bits.frameId.peek().litValue.toInt
        val resultIndex = observedResults.size
        assert(resultIndex < 2)
        assert(frameId == FrameIds(resultIndex))
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(Samples.U)
        dut.io.result.bits.outputItems(0).expect(Samples.U)
        dut.io.result.bits.outputBytes(0).expect((Samples * 4).U)
        resultCycles(resultIndex) = transferCycle
        observedResults += frameId
      }

      dut.clock.step()

      if (configFire) {
        configCycles(nextConfig) = transferCycle
        activeInputFrame = nextConfig
        nextConfig += 1
        densePosition = 0
        rawPosition = 0
      } else if (activeInputFrame >= 0) {
        if (denseFire) densePosition += 1
        if (rawFire) rawPosition += 1
        if (densePosition == Samples && rawPosition == Samples) {
          activeInputFrame = -1
        }
      }
      cycle += 1
    }

    dut.io.cfg.valid.poke(false.B)
    dut.io.index.valid.poke(false.B)
    dut.io.unpredictable.valid.poke(false.B)

    assert(cycle < 20000, s"$architecture timed out")
    assert(configCycles.forall(_ > 0))
    assert(outputEndCycles.forall(_ > 0))
    assert(resultCycles.forall(_ > 0))
    Measurement(
      architecture,
      configCycles(0),
      configCycles(1),
      outputEndCycles(0),
      outputEndCycles(1),
      resultCycles(1)
    )
  }

  it should "reduce a two-frame batch without changing results" in {
    assume(
      sys.env.get("RUN_SZ3_OVERLAP_CHARACTERIZATION").contains("1"),
      "run through scripts/run_sz3_overlap_characterization.py"
    )

    var single: Option[Measurement] = None
    test(design(dualBank = false))
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0"))
      )) { dut =>
        single = Some(measure(dut, "single_bank_prefetched"))
      }

    var dual: Option[Measurement] = None
    test(design(dualBank = true))
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0"))
      )) { dut =>
        dual = Some(measure(dut, "dual_bank_prefetched"))
      }

    val singleResult = single.get
    val dualResult = dual.get
    assert(
      singleResult.secondConfigCycle >
        singleResult.firstOutputEndCycle,
      "single-bank traversal must finish draining before reconfiguration"
    )
    assert(
      dualResult.secondConfigCycle <
        dualResult.firstOutputEndCycle,
      "dual-bank traversal must accept frame two during frame-one drain"
    )
    assert(dualResult.configGapCycles < singleResult.configGapCycles)
    assert(dualResult.batchCycles < singleResult.batchCycles)

    Seq(singleResult, dualResult).foreach { result =>
      println(
        "SZ3_OVERLAP_RESULT" +
          "|architecture=" + result.architecture +
          "|sample_count=" + Samples +
          "|frame_count=2" +
          "|first_config_cycle=" + result.firstConfigCycle +
          "|second_config_cycle=" + result.secondConfigCycle +
          "|first_output_end_cycle=" + result.firstOutputEndCycle +
          "|second_output_end_cycle=" + result.secondOutputEndCycle +
          "|second_result_cycle=" + result.secondResultCycle +
          "|config_gap_cycles=" + result.configGapCycles +
          "|batch_cycles=" + result.batchCycles
      )
    }
  }
}
