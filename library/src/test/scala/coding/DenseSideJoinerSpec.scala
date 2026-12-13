/*
 * ReMoZ | coding | DenseSideJoinerSpec
 *
 * - Join only side-requiring dense beats under arbitrary stalls.
 * - Leave an early side value untouched for a later escape.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies ordered sparse consumption and canonical joined atoms. */
class DenseSideJoinerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "DenseSideJoiner"

  it should "join only side-requiring dense beats under arbitrary stalls" in {
    test(new DenseSideJoiner(7, 16)) { dut =>
      final case class Dense(code: Int, needsSide: Boolean)
      val dense = Seq(
        Dense(0, true), Dense(64, false), Dense(65, false),
        Dense(0, true), Dense(63, false), Dense(0, true)
      )
      val side = Seq(100, 65535, 7)
      val random = new Random(0xd351d3)

      dut.io.dense.valid.poke(false.B)
      dut.io.side.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      var denseSent = 0
      var sideSent = 0
      var received = 0
      var denseHolding = false
      var sideHolding = false
      var cycles = 0
      while (received < dense.size && cycles < 3000) {
        if (!denseHolding && denseSent < dense.size && random.nextBoolean())
          denseHolding = true
        if (!sideHolding && sideSent < side.size && random.nextBoolean())
          sideHolding = true

        if (denseHolding) {
          val beat = dense(denseSent)
          dut.io.dense.valid.poke(true.B)
          dut.io.dense.bits.data.poke(beat.code.U)
          dut.io.dense.bits.needsSide.poke(beat.needsSide.B)
          dut.io.dense.bits.frameStart.poke((denseSent == 0).B)
          dut.io.dense.bits.frameEnd.poke((denseSent == dense.size - 1).B)
        } else {
          dut.io.dense.valid.poke(false.B)
        }
        if (sideHolding) {
          dut.io.side.valid.poke(true.B)
          dut.io.side.bits.data.poke(side(sideSent).U)
        } else {
          dut.io.side.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val denseFire = dut.io.dense.valid.peek().litToBoolean &&
          dut.io.dense.ready.peek().litToBoolean
        val sideFire = dut.io.side.valid.peek().litToBoolean &&
          dut.io.side.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean

        if (dut.io.out.valid.peek().litToBoolean) {
          val expected = dense(received)
          val priorSides = dense.take(received).count(_.needsSide)
          dut.io.out.bits.denseData.expect(expected.code.U)
          dut.io.out.bits.needsSide.expect(expected.needsSide.B)
          dut.io.out.bits.sideData.expect(
            (if (expected.needsSide) side(priorSides) else 0).U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == dense.size - 1).B)
        }

        dut.clock.step()
        if (denseFire) { denseSent += 1; denseHolding = false }
        if (sideFire) { sideSent += 1; sideHolding = false }
        if (outFire) received += 1
        cycles += 1
      }

      assert(cycles < 3000)
      assert(denseSent == dense.size)
      assert(sideSent == side.size)
      assert(received == dense.size)
    }
  }

  it should "leave an early side value untouched for a later escape" in {
    test(new DenseSideJoiner(7, 16)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.side.valid.poke(true.B)
      dut.io.side.bits.data.poke(99.U)
      dut.io.dense.valid.poke(true.B)
      dut.io.dense.bits.data.poke(64.U)
      dut.io.dense.bits.needsSide.poke(false.B)
      dut.io.dense.bits.frameStart.poke(true.B)
      dut.io.dense.bits.frameEnd.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.sideData.expect(0.U)
      dut.io.side.ready.expect(false.B)
      dut.clock.step()

      dut.io.dense.bits.data.poke(0.U)
      dut.io.dense.bits.needsSide.poke(true.B)
      dut.io.dense.bits.frameStart.poke(false.B)
      dut.io.dense.bits.frameEnd.poke(true.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.sideData.expect(99.U)
      dut.io.side.ready.expect(true.B)
    }
  }
}
