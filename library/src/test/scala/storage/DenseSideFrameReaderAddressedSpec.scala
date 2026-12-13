/*
 * ReMoZ | storage | DenseSideFrameReaderAddressedSpec
 *
 * - Replay a validated record exactly under independent stalls.
 * - Reject deep corruption without output and recover locally.
 */

package modularhwcomp.storage

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Locks sequential validation, addressed replay, stalls, and local recovery. */
class DenseSideFrameReaderAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "DenseSideFrameReaderAddressed"

  private val MaxItems = 8
  private val dense = Seq(9, 0, 4, 0, 7)
  private val needsSide = Seq(false, true, false, true, false)
  private val side = Seq(0x1234, 0xabcd)

  private def initialize(dut: DenseSideFrameReaderAddressed): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.metadata.ready.poke(false.B)
    dut.io.dense.ready.poke(false.B)
    dut.io.side.ready.poke(false.B)
  }

  private def pokeRecord(
      dut: DenseSideFrameReaderAddressed,
      frameId: Int,
      corruptCardinality: Boolean = false,
      corruptSentinel: Boolean = false,
      corruptPadding: Boolean = false
  ): Unit = {
    dut.io.in.bits.frameId.poke(frameId.U)
    dut.io.in.bits.denseCount.poke(dense.size.U)
    dut.io.in.bits.sideCount.poke(
      (if (corruptCardinality) side.size - 1 else side.size).U)
    dut.io.in.bits.metadata.poke(0x5a.U)
    for (index <- 0 until MaxItems) {
      val used = index < dense.size
      dut.io.in.bits.denseData(index).poke(
        (if (used) dense(index) else if (corruptPadding && index == 7) 1 else 0).U)
      dut.io.in.bits.denseNeedsSide(index).poke(
        (if (used) {
          if (corruptSentinel && index == 1) false else needsSide(index)
        } else false).B)
      dut.io.in.bits.sideData(index).poke(
        (if (index < side.size) side(index) else 0).U)
    }
  }

  private def holdUntilAccepted(
      dut: DenseSideFrameReaderAddressed,
      maxCycles: Int = 100
  ): Int = {
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < maxCycles) {
      dut.io.metadata.valid.expect(false.B)
      dut.io.dense.valid.expect(false.B)
      dut.io.side.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < maxCycles)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    cycles + 1
  }

  it should "replay a validated record exactly under independent stalls" in {
    test(new DenseSideFrameReaderAddressed(
      8,
      16,
      MaxItems,
      MaxItems,
      frameIdBits = 8,
      metadataBits = 8,
      sideSentinel = Some(0)
    )) { dut =>
      initialize(dut)
      pokeRecord(dut, frameId = 21)
      val captureCycles = holdUntilAccepted(dut)
      assert(captureCycles == 1 + MaxItems + MaxItems)

      // Metadata is stable and no stream data is released before its handshake.
      for (_ <- 0 until 3) {
        dut.io.metadata.valid.expect(true.B)
        dut.io.metadata.bits.frameId.expect(21.U)
        dut.io.metadata.bits.denseCount.expect(dense.size.U)
        dut.io.metadata.bits.sideCount.expect(side.size.U)
        dut.io.metadata.bits.metadata.expect(0x5a.U)
        dut.io.dense.valid.expect(false.B)
        dut.io.side.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.metadata.ready.poke(true.B)
      dut.clock.step()
      dut.io.metadata.ready.poke(false.B)

      val random = new Random(0xadd5e)
      val observedDense = ArrayBuffer.empty[(Int, Boolean, Boolean, Boolean)]
      val observedSide = ArrayBuffer.empty[Int]
      var cycles = 0
      while ((observedDense.size < dense.size || observedSide.size < side.size) &&
          cycles < 500) {
        val denseReady = random.nextBoolean()
        val sideReady = random.nextBoolean()
        dut.io.dense.ready.poke(denseReady.B)
        dut.io.side.ready.poke(sideReady.B)
        dut.io.error.valid.expect(false.B)

        if (denseReady && dut.io.dense.valid.peek().litToBoolean) {
          observedDense += ((
            dut.io.dense.bits.data.peek().litValue.toInt,
            dut.io.dense.bits.needsSide.peek().litToBoolean,
            dut.io.dense.bits.frameStart.peek().litToBoolean,
            dut.io.dense.bits.frameEnd.peek().litToBoolean
          ))
        }
        if (sideReady && dut.io.side.valid.peek().litToBoolean) {
          observedSide += dut.io.side.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 500)
      assert(observedDense.map(_._1).toSeq == dense)
      assert(observedDense.map(_._2).toSeq == needsSide)
      assert(observedDense.map(_._3).toSeq ==
        Seq(true, false, false, false, false))
      assert(observedDense.map(_._4).toSeq ==
        Seq(false, false, false, false, true))
      assert(observedSide.toSeq == side)
      dut.clock.step(3)
      dut.io.in.ready.expect(false.B)
    }
  }

  it should "reject deep corruption without output and recover locally" in {
    test(new DenseSideFrameReaderAddressed(
      8,
      16,
      MaxItems,
      MaxItems,
      frameIdBits = 8,
      metadataBits = 8,
      sideSentinel = Some(0),
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.io.metadata.ready.poke(true.B)
      dut.io.dense.ready.poke(true.B)
      dut.io.side.ready.poke(true.B)

      for ((cardinality, sentinel, padding) <- Seq(
        (true, false, false),
        (false, true, false),
        (false, false, true)
      )) {
        pokeRecord(
          dut,
          frameId = 30,
          corruptCardinality = cardinality,
          corruptSentinel = sentinel,
          corruptPadding = padding
        )
        dut.io.in.valid.poke(true.B)
        var sawError = false
        var cycles = 0
        while (!sawError && cycles < 100) {
          dut.io.metadata.valid.expect(false.B)
          dut.io.dense.valid.expect(false.B)
          dut.io.side.valid.expect(false.B)
          if (dut.io.error.valid.peek().litToBoolean) {
            dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
            dut.io.in.ready.expect(true.B)
            sawError = true
          }
          dut.clock.step()
          cycles += 1
        }
        assert(sawError)
        dut.io.in.valid.poke(false.B)
        dut.clock.step()
      }

      pokeRecord(dut, frameId = 31)
      holdUntilAccepted(dut)
      dut.io.metadata.valid.expect(true.B)
      dut.io.metadata.bits.frameId.expect(31.U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      var sawFirstDense = false
      var cycles = 0
      while (!sawFirstDense && cycles < 30) {
        sawFirstDense = dut.io.dense.valid.peek().litToBoolean
        if (!sawFirstDense) dut.clock.step()
        cycles += 1
      }
      assert(sawFirstDense)
      dut.io.dense.bits.data.expect(dense.head.U)
    }
  }
  it should "reject over-capacity side cardinality without modular wrap and recover" in {
    test(new DenseSideFrameReaderAddressed(
      8,
      16,
      maxDenseItems = 8,
      maxSideItems = 2,
      frameIdBits = 8,
      metadataBits = 8,
      sideSentinel = None,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.io.metadata.ready.poke(true.B)
      dut.io.dense.ready.poke(true.B)
      dut.io.side.ready.poke(true.B)

      def pokeBoundedRecord(
          frameId: Int,
          denseCount: Int,
          sideCount: Int,
          sideMarkedDense: Int,
          cleanRecovery: Boolean
      ): Unit = {
        dut.io.in.bits.frameId.poke(frameId.U)
        dut.io.in.bits.denseCount.poke(denseCount.U)
        dut.io.in.bits.sideCount.poke(sideCount.U)
        dut.io.in.bits.metadata.poke((if (cleanRecovery) 0xa5 else 0x5a).U)
        for (index <- 0 until 8) {
          val used = index < denseCount
          dut.io.in.bits.denseData(index).poke(
            (if (!used) 0 else if (cleanRecovery) 11 + index else index + 1).U)
          dut.io.in.bits.denseNeedsSide(index).poke(
            (used && index < sideMarkedDense).B)
        }
        dut.io.in.bits.sideData(0).poke(
          (if (cleanRecovery && sideCount == 1) 0x1234 else 0).U)
        dut.io.in.bits.sideData(1).poke(0.U)
      }

      // With the old two-bit derived counter, these wrapped to the declared
      // values (4 -> 0 and 5 -> 1) and were incorrectly released.
      for ((sideMarkedDense, declaredSideCount) <- Seq((4, 0), (5, 1))) {
        pokeBoundedRecord(
          frameId = 40 + sideMarkedDense,
          denseCount = 8,
          sideCount = declaredSideCount,
          sideMarkedDense = sideMarkedDense,
          cleanRecovery = false
        )
        dut.io.in.valid.poke(true.B)
        var captureCycles = 0
        while (!dut.io.in.ready.peek().litToBoolean && captureCycles < 30) {
          dut.io.metadata.valid.expect(false.B)
          dut.io.dense.valid.expect(false.B)
          dut.io.side.valid.expect(false.B)
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          captureCycles += 1
        }
        assert(captureCycles < 30)
        dut.io.in.ready.expect(true.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        dut.io.metadata.valid.expect(false.B)
        dut.io.dense.valid.expect(false.B)
        dut.io.side.valid.expect(false.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.error.valid.expect(false.B)
        dut.io.metadata.valid.expect(false.B)
        dut.io.dense.valid.expect(false.B)
        dut.io.side.valid.expect(false.B)
        dut.clock.step()
      }

      // A canonical record must still be accepted and replayed after both
      // malformed candidates; this proves local error recovery.
      pokeBoundedRecord(
        frameId = 55,
        denseCount = 3,
        sideCount = 1,
        sideMarkedDense = 1,
        cleanRecovery = true
      )
      val captureCycles = holdUntilAccepted(dut)
      assert(captureCycles == 1 + 8 + 2)
      dut.io.metadata.valid.expect(true.B)
      dut.io.metadata.bits.frameId.expect(55.U)
      dut.io.metadata.bits.denseCount.expect(3.U)
      dut.io.metadata.bits.sideCount.expect(1.U)
      dut.io.metadata.bits.metadata.expect(0xa5.U)
      dut.io.error.valid.expect(false.B)
      dut.io.dense.valid.expect(false.B)
      dut.io.side.valid.expect(false.B)
      dut.clock.step()

      val observedDense = ArrayBuffer.empty[(Int, Boolean)]
      val observedSide = ArrayBuffer.empty[Int]
      var replayCycles = 0
      while ((observedDense.size < 3 || observedSide.size < 1) &&
          replayCycles < 30) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.dense.valid.peek().litToBoolean) {
          observedDense += ((
            dut.io.dense.bits.data.peek().litValue.toInt,
            dut.io.dense.bits.needsSide.peek().litToBoolean
          ))
        }
        if (dut.io.side.valid.peek().litToBoolean) {
          observedSide += dut.io.side.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        replayCycles += 1
      }
      assert(replayCycles < 30)
      assert(observedDense.toSeq == Seq((11, true), (12, false), (13, false)))
      assert(observedSide.toSeq == Seq(0x1234))
    }
  }
}
