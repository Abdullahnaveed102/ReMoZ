/*
 * ReMoZ | prediction | P3MinMaxSubstitutionEquivalenceSpec
 *
 * - Preserve tags and samples and ignore inactive lanes combinationally.
 * - Produce the identical semantic record with the sequential service.
 */

package modularhwcomp.statistics

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Independent semantic checks for both implementations used by P3A. */
class P3MinMaxSubstitutionEquivalenceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "P3 min/max substitution"

  private val values = Seq[BigInt](65535, 0, 32768, 9, 9, 40000, 39999)
  private val padding = Seq.fill(5)(BigInt(65535))

  private def pokeBlock(dut: BlockMinMax): Unit = {
    dut.io.in.bits.tag.frameId.poke(19.U)
    dut.io.in.bits.tag.blockIndex.poke(7.U)
    dut.io.in.bits.tag.itemCount.poke(values.size.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    (values ++ padding).zipWithIndex.foreach { case (value, index) =>
      dut.io.in.bits.samples(index).poke(value.U)
    }
  }

  private def pokeBlock(dut: SequentialBlockMinMax): Unit = {
    dut.io.in.bits.tag.frameId.poke(19.U)
    dut.io.in.bits.tag.blockIndex.poke(7.U)
    dut.io.in.bits.tag.itemCount.poke(values.size.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    (values ++ padding).zipWithIndex.foreach { case (value, index) =>
      dut.io.in.bits.samples(index).poke(value.U)
    }
  }

  private def expectRecord(dut: BlockMinMax): Unit = {
    dut.io.out.bits.tag.frameId.expect(19.U)
    dut.io.out.bits.tag.blockIndex.expect(7.U)
    dut.io.out.bits.tag.itemCount.expect(values.size.U)
    dut.io.out.bits.tag.lastBlock.expect(true.B)
    (values ++ padding).zipWithIndex.foreach { case (value, index) =>
      dut.io.out.bits.samples(index).expect(value.U)
    }
    dut.io.out.bits.min.expect(0.U)
    dut.io.out.bits.max.expect(65535.U)
  }

  private def expectRecord(dut: SequentialBlockMinMax): Unit = {
    dut.io.out.bits.tag.frameId.expect(19.U)
    dut.io.out.bits.tag.blockIndex.expect(7.U)
    dut.io.out.bits.tag.itemCount.expect(values.size.U)
    dut.io.out.bits.tag.lastBlock.expect(true.B)
    (values ++ padding).zipWithIndex.foreach { case (value, index) =>
      dut.io.out.bits.samples(index).expect(value.U)
    }
    dut.io.out.bits.min.expect(0.U)
    dut.io.out.bits.max.expect(65535.U)
  }

  it should "preserve tags and samples and ignore inactive lanes combinationally" in {
    test(new BlockMinMax(16, 12, signedData = false)) { dut =>
      dut.io.out.ready.poke(false.B)
      pokeBlock(dut)
      dut.io.in.valid.poke(true.B)
      dut.io.out.valid.expect(true.B)
      expectRecord(dut)
      dut.io.in.ready.expect(false.B)
      dut.clock.step(3)
      expectRecord(dut)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "produce the identical semantic record with the sequential service" in {
    test(new SequentialBlockMinMax(16, 12, signedData = false)) { dut =>
      dut.io.out.ready.poke(false.B)
      pokeBlock(dut)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 32) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 32)
      expectRecord(dut)
      dut.clock.step(3)
      expectRecord(dut)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
