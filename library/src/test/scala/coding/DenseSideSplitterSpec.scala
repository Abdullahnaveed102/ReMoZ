/*
 * ReMoZ | coding | DenseSideSplitterSpec
 *
 * - Preserve dense order and emit only requested side values.
 * - Reject nonzero side data on a dense-only atom.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies lossless dense/side separation under independent stalls. */
class DenseSideSplitterSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "DenseSideSplitter"

  it should "preserve dense order and emit only requested side values" in {
    test(new DenseSideSplitter(7, 16)) { dut =>
      final case class Atom(code: Int, side: Option[Int])
      val atoms = Seq(
        Atom(0, Some(100)),
        Atom(64, None),
        Atom(65, None),
        Atom(0, Some(65535)),
        Atom(63, None),
        Atom(0, Some(7))
      )
      val sideValues = atoms.flatMap(_.side)
      val random = new Random(0xd351de)

      dut.io.in.valid.poke(false.B)
      dut.io.dense.ready.poke(false.B)
      dut.io.side.ready.poke(false.B)

      var sent = 0
      var denseSeen = 0
      var sideSeen = 0
      var holding = false
      var cycles = 0
      while ((denseSeen < atoms.size || sideSeen < sideValues.size) &&
          cycles < 2000) {
        if (!holding && sent < atoms.size && random.nextBoolean()) holding = true
        if (holding) {
          val atom = atoms(sent)
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.denseData.poke(atom.code.U)
          dut.io.in.bits.needsSide.poke(atom.side.nonEmpty.B)
          dut.io.in.bits.sideData.poke(atom.side.getOrElse(0).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == atoms.size - 1).B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.dense.ready.poke(random.nextBoolean().B)
        dut.io.side.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val denseFire = dut.io.dense.valid.peek().litToBoolean &&
          dut.io.dense.ready.peek().litToBoolean
        val sideFire = dut.io.side.valid.peek().litToBoolean &&
          dut.io.side.ready.peek().litToBoolean

        if (dut.io.dense.valid.peek().litToBoolean) {
          val expected = atoms(denseSeen)
          dut.io.dense.bits.data.expect(expected.code.U)
          dut.io.dense.bits.needsSide.expect(expected.side.nonEmpty.B)
          dut.io.dense.bits.frameStart.expect((denseSeen == 0).B)
          dut.io.dense.bits.frameEnd.expect((denseSeen == atoms.size - 1).B)
        }
        if (dut.io.side.valid.peek().litToBoolean) {
          dut.io.side.bits.data.expect(sideValues(sideSeen).U)
        }
        dut.io.error.valid.expect(false.B)

        dut.clock.step()
        if (inFire) { sent += 1; holding = false }
        if (denseFire) denseSeen += 1
        if (sideFire) sideSeen += 1
        cycles += 1
      }

      assert(cycles < 2000)
      assert(sent == atoms.size)
      assert(denseSeen == atoms.size)
      assert(sideSeen == sideValues.size)
    }
  }

  it should "reject nonzero side data on a dense-only atom" in {
    test(new DenseSideSplitter(7, 16)) { dut =>
      dut.io.dense.ready.poke(true.B)
      dut.io.side.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.denseData.poke(64.U)
      dut.io.in.bits.needsSide.poke(false.B)
      dut.io.in.bits.sideData.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)

      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.dense.valid.expect(false.B)
      dut.io.side.valid.expect(false.B)
      dut.clock.step()

      dut.io.in.valid.poke(false.B)
      dut.io.dense.valid.expect(false.B)
      dut.io.side.valid.expect(false.B)
    }
  }
}
