/*
 * ReMoZ | sz3 | Sz3DenseSideFrameStoreSyncMemSpec
 *
 * - Preserve both streams through inferred synchronous memories.
 * - Preserve both streams through explicit block RAMs.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

class Sz3DenseSideFrameStoreSyncMemSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the addressed SZ3 dense/side frame store"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def verifyRoundTrip(useExplicitBlockRam: Boolean): Unit = {
    test(new Sz3DenseSideFrameStoreSyncMem(
      maxSamples = 16,
      useExplicitBlockRam = useExplicitBlockRam
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      // Fill the entire power-of-two depth. This specifically guards against
      // truncating the last-address-plus-one comparison at address width.
      val indices = Seq(
        32768, 0, 32769, 32767, 0, 32770, 32768, 32766,
        32771, 32765, 32768, 0, 32772, 32764, 32768, 0
      )
      val unpredictable = Seq(Int.MinValue, Int.MaxValue, -17, 29)
      val random = new Random(if (useExplicitBlockRam) 0x53b1 else 0x53b0)

      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.index.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.metadata.ready.poke(false.B)
      dut.io.indexOut.ready.poke(false.B)
      dut.io.unpredictableOut.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(0x531.U)
      dut.io.cfg.bits.sampleCount.poke(indices.size.U)
      dut.io.cfg.bits.absErrorBound.poke(9.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var indexSent = 0
      var sideSent = 0
      var indexHeld = false
      var sideHeld = false
      var metadataSeen = false
      var indexReceived = 0
      var sideReceived = 0
      var cycles = 0

      while ((!metadataSeen || indexReceived < indices.size ||
          sideReceived < unpredictable.size) && cycles < 4000) {
        if (!indexHeld && indexSent < indices.size && random.nextBoolean()) {
          indexHeld = true
        }
        dut.io.index.valid.poke(indexHeld.B)
        if (indexHeld) {
          dut.io.index.bits.quantIndex.poke(indices(indexSent).U)
          dut.io.index.bits.frameStart.poke((indexSent == 0).B)
          dut.io.index.bits.frameEnd.poke(
            (indexSent == indices.size - 1).B)
        }

        if (!sideHeld && sideSent < unpredictable.size &&
            random.nextBoolean()) {
          sideHeld = true
        }
        dut.io.unpredictable.valid.poke(sideHeld.B)
        if (sideHeld) {
          dut.io.unpredictable.bits.value.poke(
            bits(unpredictable(sideSent)).U)
        }

        dut.io.metadata.ready.poke(random.nextBoolean().B)
        dut.io.indexOut.ready.poke(random.nextBoolean().B)
        dut.io.unpredictableOut.ready.poke(random.nextBoolean().B)

        val indexInFire = dut.io.index.valid.peek().litToBoolean &&
          dut.io.index.ready.peek().litToBoolean
        val sideInFire = dut.io.unpredictable.valid.peek().litToBoolean &&
          dut.io.unpredictable.ready.peek().litToBoolean
        val metadataFire = dut.io.metadata.valid.peek().litToBoolean &&
          dut.io.metadata.ready.peek().litToBoolean
        val indexOutFire = dut.io.indexOut.valid.peek().litToBoolean &&
          dut.io.indexOut.ready.peek().litToBoolean
        val sideOutFire = dut.io.unpredictableOut.valid.peek().litToBoolean &&
          dut.io.unpredictableOut.ready.peek().litToBoolean

        dut.io.error.valid.expect(false.B)
        if (dut.io.metadata.valid.peek().litToBoolean) {
          dut.io.metadata.bits.codecConfig.frameId.expect(0x531.U)
          dut.io.metadata.bits.codecConfig.sampleCount.expect(indices.size.U)
          dut.io.metadata.bits.codecConfig.absErrorBound.expect(9.U)
          dut.io.metadata.bits.unpredictableCount.expect(
            unpredictable.size.U)
        }
        if (dut.io.indexOut.valid.peek().litToBoolean) {
          dut.io.indexOut.bits.quantIndex.expect(indices(indexReceived).U)
          dut.io.indexOut.bits.frameStart.expect((indexReceived == 0).B)
          dut.io.indexOut.bits.frameEnd.expect(
            (indexReceived == indices.size - 1).B)
        }
        if (dut.io.unpredictableOut.valid.peek().litToBoolean) {
          dut.io.unpredictableOut.bits.value.expect(
            bits(unpredictable(sideReceived)).U)
        }

        dut.clock.step()
        if (indexInFire) {
          indexSent += 1
          indexHeld = false
        }
        if (sideInFire) {
          sideSent += 1
          sideHeld = false
        }
        if (metadataFire) metadataSeen = true
        if (indexOutFire) indexReceived += 1
        if (sideOutFire) sideReceived += 1
        cycles += 1
      }

      assert(cycles < 4000)
      assert(indexSent == indices.size)
      assert(sideSent == unpredictable.size)
      assert(metadataSeen)
      assert(indexReceived == indices.size)
      assert(sideReceived == unpredictable.size)
      dut.io.index.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "preserve both streams through inferred synchronous memories" in {
    verifyRoundTrip(useExplicitBlockRam = false)
  }

  it should "preserve both streams through explicit block RAMs" in {
    verifyRoundTrip(useExplicitBlockRam = true)
  }

  it should "reject malformed markers and immediately recover" in {
    test(new Sz3DenseSideFrameStoreSyncMem(maxSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.frameId.poke(7.U)
      dut.io.cfg.bits.sampleCount.poke(2.U)
      dut.io.cfg.bits.absErrorBound.poke(1.U)
      dut.io.index.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.metadata.ready.poke(true.B)
      dut.io.indexOut.ready.poke(true.B)
      dut.io.unpredictableOut.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.index.valid.poke(true.B)
      dut.io.index.bits.quantIndex.poke(32768.U)
      dut.io.index.bits.frameStart.poke(false.B)
      dut.io.index.bits.frameEnd.poke(false.B)
      dut.io.index.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      dut.io.index.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
