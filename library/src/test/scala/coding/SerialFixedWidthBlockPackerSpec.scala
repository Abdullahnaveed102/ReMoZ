/*
 * ReMoZ | coding | SerialFixedWidthBlockPackerSpec
 *
 * - Match baseline LSB-first payloads through stalls.
 * - Emit no payload for a zero-width block.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks exact serial payload construction and output reservation. */
class SerialFixedWidthBlockPackerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SerialFixedWidthBlockPacker"

  private def send(
      dut: SerialFixedWidthBlockPacker,
      offsets: Seq[Int],
      count: Int,
      width: Int,
      blockIndex: Int
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(14.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(count.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    dut.io.in.bits.base.poke(10.U)
    dut.io.in.bits.bitWidth.poke(width.U)
    offsets.zipWithIndex.foreach {
      case (value, index) => dut.io.in.bits.offsets(index).poke(value.U)
    }
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(dut: SerialFixedWidthBlockPacker): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 500) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 500)
  }

  it should "match baseline LSB-first payloads through stalls" in {
    test(new SerialFixedWidthBlockPacker(
      sampleBits = 8, maxBlockSize = 4
    )) { dut =>
      dut.io.out.ready.poke(false.B)
      send(dut, Seq(0, 1, 2, 3), count = 4, width = 2, blockIndex = 0)
      waitForResult(dut)
      dut.io.out.bits.payload.expect("he4".U)
      dut.io.out.bits.nBits.expect(8.U)
      dut.io.out.bits.nBytes.expect(1.U)
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.payload.expect("he4".U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.out.ready.poke(false.B)
      send(dut, Seq(1, 2, 15, 0), count = 3, width = 4, blockIndex = 1)
      waitForResult(dut)
      dut.io.out.bits.payload.expect("hf21".U)
      dut.io.out.bits.nBits.expect(12.U)
      dut.io.out.bits.nBytes.expect(2.U)
    }
  }

  it should "emit no payload for a zero-width block" in {
    test(new SerialFixedWidthBlockPacker(
      sampleBits = 8, maxBlockSize = 4
    )) { dut =>
      dut.io.out.ready.poke(false.B)
      send(dut, Seq(0, 0, 0, 0), count = 4, width = 0, blockIndex = 2)
      waitForResult(dut)
      dut.io.out.bits.payload.expect(0.U)
      dut.io.out.bits.nBits.expect(0.U)
      dut.io.out.bits.nBytes.expect(0.U)
    }
  }
}
