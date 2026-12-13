/*
 * ReMoZ | blocking | StaticStencilSchedulerSpec
 *
 * - Emit forward visits with canonical inactive operands.
 * - Reverse canonical positions and retain a stalled visit.
 */

package modularhwcomp.blocking

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Forward/reverse ordering, canonical padding, and stall checks. */
class StaticStencilSchedulerSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val visits = Seq(
    StaticStencilVisit(2, 0, 1, Seq(0, 1)),
    StaticStencilVisit(4, 1, 2, Seq(2)),
    StaticStencilVisit(7, 1, 3, Seq(4, 5, 6)))

  private def command(
      dut: StaticStencilScheduler,
      reverse: Boolean,
      frameId: Int): Unit = {
    dut.io.command.bits.frameId.poke(frameId.U)
    dut.io.command.bits.reverse.poke(reverse.B)
    dut.io.command.valid.poke(true.B)
    dut.clock.step()
    dut.io.command.valid.poke(false.B)
  }

  behavior of "StaticStencilScheduler"

  it should "emit forward visits with canonical inactive operands" in {
    test(new StaticStencilScheduler(visits, 8, 2, 3, 2)) { dut =>
      dut.io.command.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      command(dut, reverse = false, frameId = 19)
      visits.zipWithIndex.foreach { case (visit, position) =>
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.frameId.expect(19.U)
        dut.io.out.bits.schedulePosition.expect(position.U)
        dut.io.out.bits.address.expect(visit.address.U)
        dut.io.out.bits.level.expect(visit.level.U)
        dut.io.out.bits.kernelTag.expect(visit.kernelTag.U)
        dut.io.out.bits.operandCount.expect(visit.operandAddresses.size.U)
        (0 until 3).foreach { index =>
          val expected = visit.operandAddresses.lift(index).getOrElse(0)
          dut.io.out.bits.operandAddresses(index).expect(expected.U)
        }
        dut.io.out.bits.frameStart.expect((position == 0).B)
        dut.io.out.bits.frameEnd.expect((position == visits.size - 1).B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reverse canonical positions and retain a stalled visit" in {
    test(new StaticStencilScheduler(visits, 8, 2, 3, 2)) { dut =>
      dut.io.command.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      command(dut, reverse = true, frameId = 23)
      for (_ <- 0 until 5) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.schedulePosition.expect(2.U)
        dut.io.out.bits.address.expect(7.U)
        dut.io.out.bits.frameStart.expect(true.B)
        dut.io.out.bits.frameEnd.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      visits.reverse.zipWithIndex.foreach { case (visit, transferPosition) =>
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.schedulePosition
          .expect((visits.size - 1 - transferPosition).U)
        dut.io.out.bits.address.expect(visit.address.U)
        dut.io.out.bits.frameStart.expect((transferPosition == 0).B)
        dut.io.out.bits.frameEnd
          .expect((transferPosition == visits.size - 1).B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(false.B)
    }
  }
}
