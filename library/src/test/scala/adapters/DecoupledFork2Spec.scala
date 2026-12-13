/*
 * ReMoZ | adapters | DecoupledFork2Spec
 *
 * - Deliver every transaction exactly once to both branches.
 * - Retain branch ownership without duplicate delivery or same-edge refill.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Locks atomic, ordered delivery when the two fork sinks stall separately. */
class DecoupledFork2Spec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "DecoupledFork2"

  it should "deliver every transaction exactly once to both branches" in {
    test(new DecoupledFork2(UInt(8.W))) { dut =>
      val values = Vector(3, 17, 255, 0, 91, 42, 7)
      val random = new Random(0xf02)
      dut.io.in.valid.poke(false.B)
      dut.io.first.ready.poke(false.B)
      dut.io.second.ready.poke(false.B)

      var sent = 0
      var firstSeen = 0
      var secondSeen = 0
      var holding = false
      var cycles = 0
      while ((firstSeen < values.size || secondSeen < values.size) &&
          cycles < 2000) {
        if (!holding && sent < values.size && random.nextBoolean()) {
          holding = true
        }
        dut.io.in.valid.poke(holding.B)
        dut.io.in.bits.poke(values(math.min(sent, values.size - 1)).U)
        dut.io.first.ready.poke(random.nextBoolean().B)
        dut.io.second.ready.poke(random.nextBoolean().B)

        if (dut.io.first.valid.peekBoolean()) {
          dut.io.first.bits.expect(values(firstSeen).U)
        }
        if (dut.io.second.valid.peekBoolean()) {
          dut.io.second.bits.expect(values(secondSeen).U)
        }
        val inFire = holding && dut.io.in.ready.peekBoolean()
        val firstFire = dut.io.first.valid.peekBoolean() &&
          dut.io.first.ready.peekBoolean()
        val secondFire = dut.io.second.valid.peekBoolean() &&
          dut.io.second.ready.peekBoolean()
        dut.clock.step()
        if (inFire) { sent += 1; holding = false }
        if (firstFire) firstSeen += 1
        if (secondFire) secondSeen += 1
        cycles += 1
      }

      assert(cycles < 2000)
      assert(sent == values.size)
      assert(firstSeen == values.size)
      assert(secondSeen == values.size)
    }
  }

  it should "retain branch ownership without duplicate delivery or same-edge refill" in {
    test(new DecoupledFork2(UInt(8.W))) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.in.bits.poke(0.U)
      dut.io.first.ready.poke(false.B)
      dut.io.second.ready.poke(false.B)
      dut.clock.step()

      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.poke("h5a".U)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()

      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.poke("hc3".U)
      dut.io.first.valid.expect(true.B)
      dut.io.first.bits.expect("h5a".U)
      dut.io.second.valid.expect(true.B)
      dut.io.second.bits.expect("h5a".U)
      dut.io.in.ready.expect(false.B)

      dut.io.first.ready.poke(true.B)
      dut.clock.step()
      dut.io.first.valid.expect(false.B)
      dut.io.second.valid.expect(true.B)
      dut.io.second.bits.expect("h5a".U)
      dut.io.in.ready.expect(false.B)

      dut.io.first.ready.poke(false.B)
      dut.clock.step(3)
      dut.io.second.valid.expect(true.B)
      dut.io.second.bits.expect("h5a".U)
      dut.io.in.ready.expect(false.B)

      dut.io.second.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
      dut.io.first.valid.expect(false.B)
      dut.io.second.valid.expect(false.B)

      dut.io.in.bits.poke("hc3".U)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.first.ready.poke(true.B)
      dut.io.second.ready.poke(true.B)
      dut.io.first.valid.expect(true.B)
      dut.io.first.bits.expect("hc3".U)
      dut.io.second.valid.expect(true.B)
      dut.io.second.bits.expect("hc3".U)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }
}
