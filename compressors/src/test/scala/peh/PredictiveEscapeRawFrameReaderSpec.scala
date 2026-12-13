/*
 * ReMoZ | peh | PredictiveEscapeRawFrameReaderSpec
 *
 * - Release configuration first and replay exact samples under stalls.
 * - Reject a nonempty raw side stream without publishing metadata.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Locks raw fallback validation, metadata-before-data ordering, and replay. */
class PredictiveEscapeRawFrameReaderSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeRawFrameReader"

  private def pokeFrame(
      dut: PredictiveEscapeRawFrameReader,
      samples: Seq[Int],
      sideCount: Int = 0,
      needsSideAt: Option[Int] = None
  ): Unit = {
    dut.io.in.bits.frameId.poke(33.U)
    dut.io.in.bits.denseCount.poke(samples.size.U)
    dut.io.in.bits.sideCount.poke(sideCount.U)
    val restart = math.min(3, samples.size)
    dut.io.in.bits.metadata.poke(((BigInt(restart) << 32) | 2).U)
    for (index <- 0 until 8) {
      dut.io.in.bits.denseData(index).poke(
        (if (index < samples.size) samples(index) else 0).U)
      dut.io.in.bits.denseNeedsSide(index).poke(needsSideAt.contains(index).B)
    }
    dut.io.in.bits.sideData(0).poke((if (sideCount == 0) 0 else 1).U)
  }

  it should "release configuration first and replay exact samples under stalls" in {
    val samples = Seq(5, 9, 65535, 11, 12)
    test(new PredictiveEscapeRawFrameReader(16, signedData = false, 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.config.ready.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      pokeFrame(dut, samples)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.config.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step(2)
      dut.io.config.bits.frameId.expect(33.U)
      dut.io.config.bits.sampleCount.expect(samples.size.U)
      dut.io.config.bits.errorBound.expect(2.U)
      dut.io.config.bits.restartInterval.expect(3.U)
      dut.io.config.ready.poke(true.B)
      dut.clock.step()
      dut.io.config.ready.poke(false.B)

      var received = 0
      var cycles = 0
      while (received < samples.size && cycles < 100) {
        val ready = cycles % 3 != 1
        dut.io.out.ready.poke(ready.B)
        if (ready && dut.io.out.valid.peekBoolean()) {
          dut.io.out.bits.samples(0).expect(samples(received).U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == samples.size - 1).B)
          received += 1
        }
        dut.clock.step()
        cycles += 1
      }
      assert(received == samples.size)
    }
  }

  it should "reject a nonempty raw side stream without publishing metadata" in {
    test(new PredictiveEscapeRawFrameReader(16, signedData = false, 8)) { dut =>
      dut.io.config.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)
      pokeFrame(dut, Seq(1, 2), sideCount = 1, needsSideAt = Some(0))
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.config.valid.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
    }
  }
}
