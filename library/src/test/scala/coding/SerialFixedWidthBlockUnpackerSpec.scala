/*
 * ReMoZ | coding | SerialFixedWidthBlockUnpackerSpec
 *
 * - Recover LSB-first codes and hold them through stalls.
 * - Produce zero codes for a constant block.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies serial code extraction, constant blocks, and output reservation. */
class SerialFixedWidthBlockUnpackerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SerialFixedWidthBlockUnpacker"

  private def send(
      dut: SerialFixedWidthBlockUnpacker,
      count: Int,
      width: Int,
      payload: BigInt,
      nBytes: Int
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(12.U)
    dut.io.in.bits.tag.blockIndex.poke(1.U)
    dut.io.in.bits.tag.itemCount.poke(count.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    dut.io.in.bits.base.poke(10.U)
    dut.io.in.bits.bitWidth.poke(width.U)
    dut.io.in.bits.nBits.poke((count * width).U)
    dut.io.in.bits.nBytes.poke(nBytes.U)
    dut.io.in.bits.payload.poke(payload.U)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(dut: SerialFixedWidthBlockUnpacker): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 500) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 500)
  }

  it should "recover LSB-first codes and hold them through stalls" in {
    test(new SerialFixedWidthBlockUnpacker(
      sampleBits = 8, maxBlockSize = 4
    )) { dut =>
      dut.io.out.ready.poke(false.B)
      send(dut, count = 4, width = 2, payload = 0xe4, nBytes = 1)
      waitForResult(dut)
      Seq(0, 1, 2, 3).zipWithIndex.foreach {
        case (value, index) => dut.io.out.bits.offsets(index).expect(value.U)
      }
      dut.io.out.bits.base.expect(10.U)
      dut.io.out.bits.bitWidth.expect(2.U)
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.offsets(3).expect(3.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "produce zero codes for a constant block" in {
    test(new SerialFixedWidthBlockUnpacker(
      sampleBits = 8, maxBlockSize = 4
    )) { dut =>
      dut.io.out.ready.poke(false.B)
      send(dut, count = 4, width = 0, payload = 0, nBytes = 0)
      waitForResult(dut)
      for (index <- 0 until 4) {
        dut.io.out.bits.offsets(index).expect(0.U)
      }
      dut.io.out.bits.bitWidth.expect(0.U)
    }
  }
}
