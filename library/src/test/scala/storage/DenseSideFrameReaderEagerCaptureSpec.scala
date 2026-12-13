/*
 * ReMoZ | storage | DenseSideFrameReaderEagerCaptureSpec
 *
 * - Capture independently of validation and preserve output stalls.
 * - Reject a corrupt captured record immediately and recover.
 */

package modularhwcomp.storage

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks eager capture, immediate validation, stalls, ordering, and recovery. */
class DenseSideFrameReaderEagerCaptureSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "DenseSideFrameReaderEagerCapture"

  private def initialize(dut: DenseSideFrameReaderEagerCapture): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.metadata.ready.poke(false.B)
    dut.io.dense.ready.poke(false.B)
    dut.io.side.ready.poke(false.B)
  }

  private def pokeRecord(
      dut: DenseSideFrameReaderEagerCapture,
      frameId: Int,
      corruptCardinality: Boolean = false
  ): Unit = {
    dut.io.in.bits.frameId.poke(frameId.U)
    dut.io.in.bits.denseCount.poke(3.U)
    dut.io.in.bits.sideCount.poke((if (corruptCardinality) 0 else 1).U)
    dut.io.in.bits.metadata.poke(0x5a.U)
    val dense = Seq(9, 0, 4, 0)
    val needsSide = Seq(false, true, false, false)
    val side = Seq(0x1234, 0, 0, 0)
    for (index <- 0 until 4) {
      dut.io.in.bits.denseData(index).poke(dense(index).U)
      dut.io.in.bits.denseNeedsSide(index).poke(needsSide(index).B)
      dut.io.in.bits.sideData(index).poke(side(index).U)
    }
  }

  private def sendClean(
      dut: DenseSideFrameReaderEagerCapture,
      frameId: Int
  ): Unit = {
    pokeRecord(dut, frameId)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.io.error.valid.expect(false.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "capture independently of validation and preserve output stalls" in {
    test(new DenseSideFrameReaderEagerCapture(
      8, 16, 4, 4, frameIdBits = 8, metadataBits = 8
    )) { dut =>
      initialize(dut)
      sendClean(dut, frameId = 11)

      // Metadata becomes visible at the same latency as the baseline reader and
      // remains stable until accepted.
      for (_ <- 0 until 3) {
        dut.io.metadata.valid.expect(true.B)
        dut.io.metadata.bits.frameId.expect(11.U)
        dut.io.metadata.bits.denseCount.expect(3.U)
        dut.io.metadata.bits.sideCount.expect(1.U)
        dut.io.metadata.bits.metadata.expect(0x5a.U)
        dut.io.dense.valid.expect(false.B)
        dut.io.side.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.metadata.ready.poke(true.B)
      dut.clock.step()
      dut.io.metadata.ready.poke(false.B)

      val expectedDense = Seq((9, false), (0, true), (4, false))
      var denseIndex = 0
      var sideSeen = false
      var cycles = 0
      while ((denseIndex < expectedDense.size || !sideSeen) && cycles < 30) {
        dut.io.dense.ready.poke((cycles % 2 == 0).B)
        dut.io.side.ready.poke((cycles >= 2).B)
        if (dut.io.dense.valid.peek().litToBoolean) {
          val (data, needsSide) = expectedDense(denseIndex)
          dut.io.dense.bits.data.expect(data.U)
          dut.io.dense.bits.needsSide.expect(needsSide.B)
          dut.io.dense.bits.frameStart.expect((denseIndex == 0).B)
          dut.io.dense.bits.frameEnd.expect(
            (denseIndex == expectedDense.size - 1).B)
        }
        if (dut.io.side.valid.peek().litToBoolean) {
          dut.io.side.bits.data.expect(0x1234.U)
        }
        val denseFire = dut.io.dense.valid.peek().litToBoolean &&
          dut.io.dense.ready.peek().litToBoolean
        val sideFire = dut.io.side.valid.peek().litToBoolean &&
          dut.io.side.ready.peek().litToBoolean
        dut.clock.step()
        if (denseFire) denseIndex += 1
        if (sideFire) sideSeen = true
        cycles += 1
      }
      assert(denseIndex == expectedDense.size)
      assert(sideSeen)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "reject a corrupt captured record immediately and recover" in {
    test(new DenseSideFrameReaderEagerCapture(
      8, 16, 4, 4, frameIdBits = 8, metadataBits = 8
    )) { dut =>
      initialize(dut)
      dut.io.metadata.ready.poke(true.B)
      dut.io.dense.ready.poke(true.B)
      dut.io.side.ready.poke(true.B)

      pokeRecord(dut, frameId = 12, corruptCardinality = true)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.metadata.valid.expect(false.B)
      dut.io.dense.valid.expect(false.B)
      dut.io.side.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      sendClean(dut, frameId = 13)
      dut.io.metadata.valid.expect(true.B)
      dut.io.metadata.bits.frameId.expect(13.U)
      dut.clock.step()
      dut.io.dense.valid.expect(true.B)
      dut.io.dense.bits.data.expect(9.U)
    }
  }
}
