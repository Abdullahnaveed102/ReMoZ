/*
 * ReMoZ | hpez | HpezFp32Traversal16x16Spec
 *
 * - Match every official HPEZ Q2 traced level and address.
 * - Select the traced Q2 formula classes and valid operands.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.io.Source

/** Official trace equivalence, metadata, and stall checks. */
class HpezFp32Traversal16x16Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  import HpezBinary32InterpolationKind._

  private val tracePath =
    "src/test/resources/hpez/hpez_q2_reference_trace.csv"

  private def tracedLevelAddresses: Seq[(Int, Int)] = {
    val source = Source.fromFile(tracePath)
    try source.getLines().collect {
      case line if line.startsWith("QTRACE,") =>
        val fields = line.split(',')
        fields(1).toInt -> fields(2).toInt
    }.toVector
    finally source.close()
  }

  behavior of "HpezFp32Q2Schedule16x16"

  it should "match every official HPEZ Q2 traced level and address" in {
    val visits = HpezFp32Q2Schedule16x16.visits
    assert(visits.map(visit => visit.level -> visit.address) ==
      tracedLevelAddresses)
    assert(visits.groupBy(_.level).view.mapValues(_.size).toMap ==
      Map(4 -> 3, 3 -> 12, 2 -> 48, 1 -> 192))
    assert(visits.map(_.address).distinct.size == 255)
    assert(visits.map(_.address).toSet == (1 until 256).toSet)
  }

  it should "select the traced Q2 formula classes and valid operands" in {
    val visits = HpezFp32Q2Schedule16x16.visits
    val tags = visits.groupBy(_.kernelTag).view.mapValues(_.size).toMap
    assert(tags(CopyLeft.litValue.toInt) == 3)
    assert(tags(Linear.litValue.toInt) == 42)
    assert(tags(Lorenzo.litValue.toInt) == 42)
    assert(tags(QuadraticFront.litValue.toInt) == 24)
    assert(tags(QuadraticBack.litValue.toInt) == 24)
    assert(tags(CubicNatural.litValue.toInt) == 48)
    assert(tags(CubicAdjacentNatural.litValue.toInt) == 72)
    assert(visits.forall(visit =>
      visit.operandAddresses.nonEmpty &&
        visit.operandAddresses.size <= 6 &&
        visit.operandAddresses.forall(address => address >= 0 && address < 256)))
  }

  behavior of "HpezFp32Traversal16x16"

  it should "emit the complete stable family-typed traversal" in {
    val visits = HpezFp32Q2Schedule16x16.visits
    test(new HpezFp32Traversal16x16) { dut =>
      dut.io.command.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.command.bits.frameId.poke(71.U)
      dut.io.command.bits.reverse.poke(false.B)
      dut.io.command.valid.poke(true.B)
      dut.clock.step()
      dut.io.command.valid.poke(false.B)

      visits.zipWithIndex.foreach { case (visit, position) =>
        if (position == 96) {
          dut.io.out.ready.poke(false.B)
          for (_ <- 0 until 4) {
            dut.io.out.valid.expect(true.B)
            dut.io.out.bits.address.expect(visit.address.U)
            dut.io.out.bits.schedulePosition.expect(position.U)
            dut.clock.step()
          }
          dut.io.out.ready.poke(true.B)
        }
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.frameId.expect(71.U)
        dut.io.out.bits.schedulePosition.expect(position.U)
        dut.io.out.bits.address.expect(visit.address.U)
        dut.io.out.bits.level.expect(visit.level.U)
        assert(dut.io.out.bits.kind.peek().litValue == visit.kernelTag,
          s"kernel tag mismatch at schedule position $position")
        dut.io.out.bits.operandCount.expect(visit.operandAddresses.size.U)
        visit.operandAddresses.indices.foreach(index =>
          dut.io.out.bits.operandAddresses(index)
            .expect(visit.operandAddresses(index).U))
        (visit.operandAddresses.size until 6).foreach(index =>
          dut.io.out.bits.operandAddresses(index).expect(0.U))
        dut.io.out.bits.frameStart.expect((position == 0).B)
        dut.io.out.bits.frameEnd.expect((position == 254).B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(false.B)
    }
  }
}
