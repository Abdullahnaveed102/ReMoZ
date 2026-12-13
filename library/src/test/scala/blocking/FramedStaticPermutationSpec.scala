/*
 * ReMoZ | blocking | FramedStaticPermutationSpec
 *
 * - Apply arbitrary reciprocal schedules under independent stalls.
 * - Reject a malformed frame and recover on the next complete frame.
 */

package modularhwcomp.blocking

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact permutation, reciprocal-schedule, stall, and recovery checks. */
class FramedStaticPermutationSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def transfer(
      dut: FramedStaticPermutation,
      input: IndexedSeq[BigInt],
      expected: IndexedSeq[BigInt],
      seed: Int): Unit = {
    val random = new Random(seed)
    input.indices.foreach { index =>
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.in.bits.samples(0).poke(input(index).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == input.size - 1).B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }

    val observed = ArrayBuffer.empty[BigInt]
    var cycles = 0
    while (observed.size < expected.size && cycles < 10000) {
      val ready = random.nextBoolean()
      dut.io.out.ready.poke(ready.B)
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.samples(0).expect(expected(observed.size).U)
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect((observed.isEmpty).B)
        dut.io.out.bits.frameEnd.expect(
          (observed.size == expected.size - 1).B)
        if (ready) observed += dut.io.out.bits.samples(0).peek().litValue
      }
      dut.clock.step()
      cycles += 1
    }
    assert(observed.toIndexedSeq == expected)
  }

  behavior of "FramedStaticPermutation"

  it should "apply arbitrary reciprocal schedules under independent stalls" in {
    val schedule = IndexedSeq(2, 0, 3, 1)
    val inverse = schedule.indices.map(schedule.indexOf)
    val input = IndexedSeq[BigInt](0x10, 0x21, 0x32, 0x43)
    val permuted = schedule.map(input)
    test(new FramedStaticPermutation(4, 8, schedule)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      transfer(dut, input, permuted, seed = 0x51a7)
    }
    test(new FramedStaticPermutation(4, 8, inverse)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      transfer(dut, permuted, input, seed = 0x71a5)
    }
  }

  it should "reject a malformed frame and recover on the next complete frame" in {
    val schedule = IndexedSeq(1, 3, 0, 2)
    val input = IndexedSeq[BigInt](4, 7, 9, 12)
    test(new FramedStaticPermutation(4, 8, schedule)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.samples(0).poke(99.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(
        modularhwcomp.protocol.StreamStatus.ProtocolViolation)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      transfer(dut, input, schedule.map(input), seed = 0x1357)
    }
  }
}
