/*
 * ReMoZ | experiments | ContributorTaggedXorSpec
 *
 * - Match an independent encoder reference across stored widths and lane capacities.
 * - Decode independently supplied legal masked records with randomized stalls.
 */

package modularhwcomp.experiments

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import scala.util.Random

/** Independent XOR reference plus active-prefix, frame-tag and stall checks. */
class ContributorTaggedXorSpec extends AnyFlatSpec with ChiselScalatestTester {
  private case class Beat(values: Vector[BigInt], frameId: Int, position: Long, start: Boolean, end: Boolean)

  private def exercise(dut: ContributorTaggedXorTransform, decode: Boolean): Unit = {
    val random = new Random(if (decode) 0x584f5244L else 0x584f5245L)
    val beats = Vector.tabulate(48) { index =>
      val count = 1 + random.nextInt(dut.lanes)
      Beat(Vector.fill(count)(BigInt(dut.valueBits, random)), index / 6, index % 6,
        start = index % 6 == 0, end = index % 6 == 5)
    }
    var sent, received, cycles = 0
    var holding = false
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    while (received < beats.size && cycles < 1000) {
      if (!holding && sent < beats.size && random.nextInt(3) != 0) holding = true
      val input = beats.lift(sent).getOrElse(Beat(Vector(BigInt(0)), 0, 0, false, false))
      dut.io.in.valid.poke(holding.B)
      dut.io.in.bits.count.poke(input.values.size.U)
      dut.io.in.bits.tag.frameId.poke(input.frameId.U)
      dut.io.in.bits.tag.position.poke(input.position.U)
      dut.io.in.bits.tag.frameStart.poke(input.start.B)
      dut.io.in.bits.tag.frameEnd.poke(input.end.B)
      for (lane <- 0 until dut.lanes)
        dut.io.in.bits.values(lane).poke(input.values.lift(lane).getOrElse(BigInt(0)).U)
      val ready = random.nextBoolean()
      dut.io.out.ready.poke(ready.B)
      val inputFire = holding && dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean) {
        val expected = beats(received)
        dut.io.out.bits.count.expect(expected.values.size.U)
        dut.io.out.bits.tag.frameId.expect(expected.frameId.U)
        dut.io.out.bits.tag.position.expect(expected.position.U)
        dut.io.out.bits.tag.frameStart.expect(expected.start.B)
        dut.io.out.bits.tag.frameEnd.expect(expected.end.B)
        for (lane <- 0 until dut.lanes)
          dut.io.out.bits.values(lane).expect(expected.values.lift(lane)
            .map(_ ^ dut.mask).getOrElse(BigInt(0)).U)
        if (ready) received += 1
      }
      dut.clock.step()
      if (inputFire) { sent += 1; holding = false }
      cycles += 1
    }
    assert(sent == beats.size && received == beats.size && cycles < 1000)
  }

  behavior of "contributor tagged XOR transform"

  it should "match an independent encoder reference across stored widths and lane capacities" in {
    for ((lanes, bits) <- Vector((1, 8), (3, 16), (4, 32)))
      test(new ContributorTaggedXorTransform(lanes, bits, BigInt(0xa5), decode = false)) { dut =>
        exercise(dut, decode = false)
      }
  }

  it should "decode independently supplied legal masked records with randomized stalls" in {
    test(new ContributorTaggedXorTransform(3, 16, BigInt(0x5a), decode = true)) { dut =>
      exercise(dut, decode = true)
    }
  }

  it should "preserve all legal stored patterns through the strict reciprocal composition" in {
    test(new ContributorTaggedXorRoundTrip(3, 16, BigInt(0xa5))) { dut =>
      val random = new Random(0x58524f55L)
      val values = Vector(Vector[BigInt](0, 0xffff, 0x8000), Vector[BigInt](0xa5),
        Vector[BigInt](1, 0x7fff)) ++ Vector.fill(32)(Vector.fill(3)(BigInt(16, random)))
      for ((beat, index) <- values.zipWithIndex) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.count.poke(beat.size.U)
        dut.io.in.bits.tag.frameId.poke((index / 3).U)
        dut.io.in.bits.tag.position.poke(index.U)
        dut.io.in.bits.tag.frameStart.poke((index % 3 == 0).B)
        dut.io.in.bits.tag.frameEnd.poke((index % 3 == 2 || index == values.size - 1).B)
        for (lane <- 0 until 3)
          dut.io.in.bits.values(lane).poke(beat.lift(lane).getOrElse(BigInt(0)).U)
        dut.io.out.ready.poke(false.B)
        for (_ <- 0 until 1 + random.nextInt(5)) {
          dut.io.in.ready.expect(false.B)
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.count.expect(beat.size.U)
          dut.io.out.bits.tag.frameId.expect((index / 3).U)
          dut.io.out.bits.tag.position.expect(index.U)
          dut.io.out.bits.tag.frameStart.expect((index % 3 == 0).B)
          dut.io.out.bits.tag.frameEnd.expect((index % 3 == 2 || index == values.size - 1).B)
          for (lane <- 0 until 3)
            dut.io.out.bits.values(lane).expect(beat.lift(lane).getOrElse(BigInt(0)).U)
          dut.clock.step()
        }
        dut.io.out.ready.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
    }
  }

  private def illegalRecord(count: Int, inactiveNonzero: Boolean): Unit = {
    intercept[ChiselAssertionError] {
      test(new ContributorTaggedXorTransform(3, 16, BigInt(0x5a), decode = false)) { dut =>
        dut.io.in.valid.poke(true.B)
        dut.io.out.ready.poke(true.B)
        dut.io.in.bits.count.poke(count.U)
        dut.io.in.bits.tag.frameId.poke(0.U)
        dut.io.in.bits.tag.position.poke(0.U)
        dut.io.in.bits.tag.frameStart.poke(true.B)
        dut.io.in.bits.tag.frameEnd.poke(true.B)
        for (lane <- 0 until 3)
          dut.io.in.bits.values(lane).poke((if (inactiveNonzero && lane == 2) 1 else 0).U)
        dut.clock.step()
      }
    }
  }

  it should "assert the declared active-prefix count precondition on accepted records" in {
    illegalRecord(count = 0, inactiveNonzero = false)
  }

  it should "assert the declared canonical-zero inactive-lane precondition" in {
    illegalRecord(count = 1, inactiveNonzero = true)
  }
}
