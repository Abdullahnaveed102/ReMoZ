/*
 * ReMoZ | blocking | StaticIndexLevelSchedulerSpec
 *
 * - Emit an arbitrary elaboration schedule exactly under stalls.
 * - Match every pinned MGARD address and owning level.
 */

package modularhwcomp.blocking

import chisel3._
import chiseltest._
import modularhwcomp.families.mgard.{
  MgardFp32HierarchyProfile64,
  MgardFp32HierarchySchedule64
}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exhaustive forward/reverse and stall checks for hierarchical scheduling. */
class StaticIndexLevelSchedulerSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "StaticIndexLevelScheduler"

  private def collect(
      dut: StaticIndexLevelScheduler,
      reverse: Boolean,
      seed: Int): Seq[(Int, Int, Int, Boolean, Boolean)] = {
    val observed = ArrayBuffer.empty[(Int, Int, Int, Boolean, Boolean)]
    val random = new Random(seed)
    dut.io.command.bits.frameId.poke(23.U)
    dut.io.command.bits.reverse.poke(reverse.B)
    dut.io.command.valid.poke(true.B)
    dut.io.out.ready.poke(false.B)
    dut.clock.step()
    dut.io.command.valid.poke(false.B)

    var cycles = 0
    while (observed.size < dut.itemCount && cycles < 10000) {
      dut.io.out.ready.poke(random.nextBoolean().B)
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        dut.io.out.bits.frameId.expect(23.U)
        observed += ((
          dut.io.out.bits.schedulePosition.peek().litValue.toInt,
          dut.io.out.bits.address.peek().litValue.toInt,
          dut.io.out.bits.level.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean))
      }
      dut.clock.step()
      cycles += 1
    }
    assert(observed.size == dut.itemCount)
    dut.io.command.ready.expect(true.B)
    observed.toSeq
  }

  it should "emit an arbitrary elaboration schedule exactly under stalls" in {
    val order = Seq(0, 7, 3, 1, 5, 2, 6, 4)
    val levels = Seq(0, 0, 1, 2, 2, 3, 3, 3)
    test(new StaticIndexLevelScheduler(order, levels)) { dut =>
      val forward = collect(dut, reverse = false, seed = 0x51a7)
      val expected = order.indices.map(index => (
        index, order(index), levels(index), index == 0, index == order.size - 1))
      assert(forward == expected)

      val reverse = collect(dut, reverse = true, seed = 0x71a5)
      val expectedReverse = order.indices.reverse.zipWithIndex.map {
        case (position, transfer) =>
          (position, order(position), levels(position),
            transfer == 0, transfer == order.size - 1)
      }
      assert(reverse == expectedReverse)
    }
  }

  it should "match every pinned MGARD address and owning level" in {
    test(new MgardFp32HierarchySchedule64) { dut =>
      val observed = collect(dut, reverse = false, seed = 0x6d67)
      val expected = MgardFp32HierarchyProfile64.AddressOrder.indices.map {
        position => (
          position,
          MgardFp32HierarchyProfile64.AddressOrder(position),
          MgardFp32HierarchyProfile64.OwningLevels(position),
          position == 0,
          position == MgardFp32HierarchyProfile64.SampleCount - 1)
      }
      assert(observed == expected)
      assert(observed.map(_._2).sorted == (0 until 64))
      assert(observed.groupBy(_._3).view.mapValues(_.size).toMap ==
        Map(0 -> 2, 1 -> 1, 2 -> 2, 3 -> 4, 4 -> 8, 5 -> 16, 6 -> 31))
    }
  }
}
