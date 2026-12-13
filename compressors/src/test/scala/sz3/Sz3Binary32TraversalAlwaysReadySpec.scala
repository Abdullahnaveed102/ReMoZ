/*
 * ReMoZ | sz3 | Sz3Binary32TraversalAlwaysReadySpec
 *
 * - Retain the oracle result when dense and raw sinks never stall.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorFlags
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Regression for the forward traversal with independently always-ready sinks. */
class Sz3Binary32TraversalAlwaysReadySpec extends AnyFlatSpec
    with ChiselScalatestTester {
  it should "retain the oracle result when dense and raw sinks never stall" in {
    test(new Sz3Binary32TraversalCompressor(maxSamples = 6))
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
        val expected = Sz3Binary32TraversalOracle(samples, bound)

        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.index.ready.poke(true.B)
        dut.io.unpredictable.ready.poke(true.B)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.cfg.bits.frameId.poke(130.U)
        dut.io.cfg.bits.sampleCount.poke(samples.size.U)
        dut.io.cfg.bits.errorBoundBits.poke(bound.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        var sent = 0
        var dense = 0
        var raw = 0
        var done = false
        var cycles = 0
        while (!done && cycles < 30000) {
          dut.io.in.valid.poke((sent < samples.size).B)
          if (sent < samples.size) {
            dut.io.in.bits.samples(0).poke(samples(sent).U)
            dut.io.in.bits.nSamples.poke(1.U)
            dut.io.in.bits.frameStart.poke((sent == 0).B)
            dut.io.in.bits.frameEnd.poke((sent + 1 == samples.size).B)
          }
          val inFire = dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
          val indexFire = dut.io.index.valid.peek().litToBoolean
          val rawFire = dut.io.unpredictable.valid.peek().litToBoolean
          if (indexFire) {
            dut.io.index.bits.quantIndex.expect(expected.indices(dense).U)
            dense += 1
          }
          if (rawFire) {
            val actualRaw = dut.io.unpredictable.bits.value.peek().litValue
            assert(actualRaw == BigInt(expected.raw(raw)),
              s"raw event $raw at dense=$dense cycle=$cycles: " +
                f"actual=0x$actualRaw%x expected=0x${expected.raw(raw)}%x")
            raw += 1
          }
          if (dut.io.result.valid.peek().litToBoolean) {
            dut.io.result.bits.status.expect(StreamStatus.Success)
            dut.io.result.bits.outputItems(1).expect(expected.raw.size.U)
            done = true
          }
          dut.clock.step()
          if (inFire) sent += 1
          cycles += 1
        }
        assert(cycles < 30000 && done)
        assert(dense == expected.indices.size)
        assert(raw == expected.raw.size)
      }
  }
}
