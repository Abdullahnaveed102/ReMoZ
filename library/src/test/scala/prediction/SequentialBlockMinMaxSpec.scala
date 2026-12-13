/*
 * ReMoZ | prediction | SequentialBlockMinMaxSpec
 *
 * - Scan only valid signed lanes and hold the result under stalls.
 * - Handle a one-item unsigned block without an extra comparison.
 */

package modularhwcomp.statistics

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.signedBits
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies sequential ordering, partial blocks, and reserved output behavior. */
class SequentialBlockMinMaxSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SequentialBlockMinMax"

  private def drive(
      dut: SequentialBlockMinMax,
      values: Seq[BigInt],
      padding: Seq[BigInt]
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(7.U)
    dut.io.in.bits.tag.blockIndex.poke(3.U)
    dut.io.in.bits.tag.itemCount.poke(values.size.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    (values ++ padding).zipWithIndex.foreach {
      case (value, index) => dut.io.in.bits.samples(index).poke(value.U)
    }
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(dut: SequentialBlockMinMax): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
  }

  it should "scan only valid signed lanes and hold the result under stalls" in {
    test(new SequentialBlockMinMax(
      sampleBits = 16, maxBlockSize = 6, signedData = true
    )) { dut =>
      val valid = Seq[BigInt](-10, 5, -3, 100).map(signedBits(_, 16))
      val padding = Seq(signedBits(-32768, 16), signedBits(32767, 16))
      dut.io.out.ready.poke(false.B)
      drive(dut, valid, padding)
      waitForResult(dut)

      dut.io.out.bits.min.expect(signedBits(-10, 16).U)
      dut.io.out.bits.max.expect(signedBits(100, 16).U)
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.min.expect(signedBits(-10, 16).U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "handle a one-item unsigned block without an extra comparison" in {
    test(new SequentialBlockMinMax(
      sampleBits = 8, maxBlockSize = 4, signedData = false
    )) { dut =>
      dut.io.out.ready.poke(false.B)
      drive(dut, Seq(BigInt(250)), Seq(BigInt(0), BigInt(1), BigInt(2)))
      waitForResult(dut)
      dut.io.out.bits.min.expect(250.U)
      dut.io.out.bits.max.expect(250.U)
      dut.io.out.bits.samples(0).expect(250.U)
    }
  }
}
