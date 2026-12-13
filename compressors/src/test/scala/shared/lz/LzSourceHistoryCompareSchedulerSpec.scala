/*
 * ReMoZ | shared / lz | LzSourceHistoryCompareSchedulerSpec
 *
 * - Stop the registered-read path on the first mismatch.
 * - Mark an equal final comparison at the exclusive boundary.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

private final case class ObservedComparison(
    current: Int,
    candidate: Int,
    position: Int,
    first: Boolean,
    last: Boolean
)

/** Checks ordered reads, mismatch termination, boundaries, stalls, and validation. */
class LzSourceHistoryCompareSchedulerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzSourceHistoryCompareScheduler"

  private def sendProbe(
      dut: LzSourceHistoryCompareScheduler,
      position: Int,
      candidatePosition: Int,
      offset: Int,
      compareEnd: Int
  ): Unit = {
    dut.io.currentReadValid.poke(true.B)
    dut.io.candidateReadValid.poke(true.B)
    dut.io.probe.bits.position.poke(position.U)
    dut.io.probe.bits.candidatePosition.poke(candidatePosition.U)
    dut.io.probe.bits.offset.poke(offset.U)
    dut.io.probe.bits.compareEndExclusive.poke(compareEnd.U)
    dut.io.probe.valid.poke(true.B)
    while (!dut.io.probe.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.probe.valid.poke(false.B)
  }

  private def collect(
      dut: LzSourceHistoryCompareScheduler,
      source: Seq[Int],
      expectedCount: Int
  ): Seq[ObservedComparison] = {
    val observed = ArrayBuffer.empty[ObservedComparison]
    var cycles = 0
    while (observed.size < expectedCount && cycles < 100) {
      val currentAddress = dut.io.currentReadAddress.peek().litValue.toInt
      val candidateAddress = dut.io.candidateReadAddress.peek().litValue.toInt
      dut.io.currentReadData.poke(source(currentAddress).U)
      dut.io.candidateReadData.poke(source(candidateAddress).U)
      dut.io.out.ready.poke((cycles % 3 != 1).B)

      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        observed += ObservedComparison(
          dut.io.out.bits.currentByte.peek().litValue.toInt,
          dut.io.out.bits.candidateByte.peek().litValue.toInt,
          dut.io.out.bits.position.peek().litValue.toInt,
          dut.io.out.bits.first.peek().litToBoolean,
          dut.io.out.bits.lastComparison.peek().litToBoolean
        )
      }
      dut.clock.step()
      cycles += 1
    }
    assert(observed.size == expectedCount && cycles < 100)
    observed.toSeq
  }

  it should "stop the registered-read path on the first mismatch" in {
    test(new LzSourceHistoryCompareScheduler(
      useRegisteredReadBoundary = true)) { dut =>
      val source = "abcdabXd".getBytes("US-ASCII").map(_ & 0xff).toSeq
      dut.io.currentReadData.poke(0.U)
      dut.io.candidateReadData.poke(0.U)
      dut.io.out.ready.poke(false.B)
      sendProbe(dut, position = 4, candidatePosition = 0,
        offset = 4, compareEnd = 8)
      val observed = collect(dut, source, expectedCount = 3)
      assert(observed.map(_.position) == Seq(4, 5, 6))
      assert(observed.map(_.current) == Seq('a', 'b', 'X').map(_.toInt))
      assert(observed.map(_.candidate) == Seq('a', 'b', 'c').map(_.toInt))
      assert(observed.head.first)
      assert(!observed.last.last)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "mark an equal final comparison at the exclusive boundary" in {
    test(new LzSourceHistoryCompareScheduler) { dut =>
      val source = "abcdabcd".getBytes("US-ASCII").map(_ & 0xff).toSeq
      dut.io.currentReadData.poke(0.U)
      dut.io.candidateReadData.poke(0.U)
      dut.io.out.ready.poke(false.B)
      sendProbe(dut, position = 4, candidatePosition = 0,
        offset = 4, compareEnd = 8)
      val observed = collect(dut, source, expectedCount = 4)
      assert(observed.map(_.position) == Seq(4, 5, 6, 7))
      assert(observed.last.last)
      assert(observed.count(_.first) == 1)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject zero and inconsistent backward offsets" in {
    test(new LzSourceHistoryCompareScheduler) { dut =>
      dut.io.currentReadData.poke(0.U)
      dut.io.candidateReadData.poke(0.U)
      dut.io.out.ready.poke(true.B)
      sendProbe(dut, position = 4, candidatePosition = 0,
        offset = 0, compareEnd = 8)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.InvalidOffset)

      dut.clock.step()
      sendProbe(dut, position = 4, candidatePosition = 0,
        offset = 3, compareEnd = 8)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
    }
  }
}
