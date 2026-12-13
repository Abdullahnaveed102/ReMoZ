/*
 * ReMoZ | coding | ZeroBitmapCodecSpec
 *
 * - Compact zeros neutrally while preserving order and backpressure.
 * - Select sparse mode and retain nonzero values in source order.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.SampleBlock
import org.scalatest.flatspec.AnyFlatSpec

/** Covers sparse selection, raw fallback, compaction order, and exact joining. */
class ZeroBitmapCodecSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZeroBitmapSplitter and ZeroBitmapJoiner"

  private def pokeBlock(
      block: SampleBlock,
      values: Seq[BigInt],
      blockIndex: Int,
      last: Boolean
  ): Unit = {
    block.tag.frameId.poke(9.U)
    block.tag.blockIndex.poke(blockIndex.U)
    block.tag.itemCount.poke(values.size.U)
    block.tag.lastBlock.poke(last.B)
    for (index <- block.samples.indices) {
      block.samples(index).poke(values.lift(index).getOrElse(BigInt(0)).U)
    }
  }

  it should "compact zeros neutrally while preserving order and backpressure" in {
    test(new ZeroBitmapCompactor(sampleBits = 16, maxBlockSize = 8)) { dut =>
      val values = Seq[BigInt](0, 7, 0, 11, 13, 0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      pokeBlock(dut.io.in.bits, values, blockIndex = 4, last = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.tag.blockIndex.expect(4.U)
      dut.io.out.bits.tag.itemCount.expect(values.size.U)
      dut.io.out.bits.tag.lastBlock.expect(true.B)
      dut.io.out.bits.bitmap.expect(0x1a.U)
      dut.io.out.bits.valueCount.expect(3.U)
      Seq(7, 11, 13, 0, 0, 0, 0, 0).zipWithIndex.foreach {
        case (value, index) => dut.io.out.bits.values(index).expect(value.U)
      }

      val heldBitmap = dut.io.out.bits.bitmap.peek().litValue
      val heldValues = dut.io.out.bits.values.map(_.peek().litValue)
      dut.clock.step(3)
      assert(dut.io.out.bits.bitmap.peek().litValue == heldBitmap)
      assert(dut.io.out.bits.values.map(_.peek().litValue) == heldValues)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "select sparse mode and retain nonzero values in source order" in {
    test(new ZeroBitmapSplitter(sampleBits = 16, maxBlockSize = 8)) { dut =>
      val values = Seq[BigInt](0, 7, 0, 0, 9, 0, 0, 0)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      pokeBlock(dut.io.in.bits, values, 0, last = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.raw.expect(false.B)
      dut.io.out.bits.bitmap.expect(BigInt("12", 16).U)
      dut.io.out.bits.valueCount.expect(2.U)
      dut.io.out.bits.values(0).expect(7.U)
      dut.io.out.bits.values(1).expect(9.U)

      val held = (
        dut.io.out.bits.raw.peek().litToBoolean,
        dut.io.out.bits.bitmap.peek().litValue,
        dut.io.out.bits.valueCount.peek().litValue,
        dut.io.out.bits.values(0).peek().litValue,
        dut.io.out.bits.values(1).peek().litValue
      )
      dut.clock.step(3)
      assert((
        dut.io.out.bits.raw.peek().litToBoolean,
        dut.io.out.bits.bitmap.peek().litValue,
        dut.io.out.bits.valueCount.peek().litValue,
        dut.io.out.bits.values(0).peek().litValue,
        dut.io.out.bits.values(1).peek().litValue
      ) == held)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "select raw mode when the bitmap representation is not smaller" in {
    test(new ZeroBitmapSplitter(sampleBits = 16, maxBlockSize = 8)) { dut =>
      val values = Seq[BigInt](1, 2, 3, 4, 5)
      dut.io.out.ready.poke(true.B)
      pokeBlock(dut.io.in.bits, values, 1, last = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.raw.expect(true.B)
      dut.io.out.bits.bitmap.expect(0.U)
      dut.io.out.bits.valueCount.expect(values.size.U)
      values.zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.values(index).expect(value.U)
      }
    }
  }

  it should "join sparse and raw records into exact sample blocks" in {
    test(new ZeroBitmapJoiner(sampleBits = 16, maxBlockSize = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def run(raw: Boolean, bitmap: Int, values: Seq[Int], expected: Seq[Int]): Unit = {
        dut.io.in.bits.tag.frameId.poke(11.U)
        dut.io.in.bits.tag.blockIndex.poke(0.U)
        dut.io.in.bits.tag.itemCount.poke(expected.size.U)
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        dut.io.in.bits.raw.poke(raw.B)
        dut.io.in.bits.bitmap.poke(bitmap.U)
        dut.io.in.bits.valueCount.poke(values.size.U)
        for (index <- dut.io.in.bits.values.indices) {
          dut.io.in.bits.values(index).poke(values.lift(index).getOrElse(0).U)
        }
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
        expected.zipWithIndex.foreach { case (value, index) =>
          dut.io.out.bits.samples(index).expect(value.U)
        }
        dut.clock.step()
      }

      run(raw = false, bitmap = 0x12, values = Seq(7, 9),
        expected = Seq(0, 7, 0, 0, 9, 0, 0, 0))
      run(raw = true, bitmap = 0, values = Seq(1, 2, 3),
        expected = Seq(1, 2, 3))
    }
  }
  it should "treat IEEE positive zero and negative zero as distinct stored patterns" in {
    test(new ZeroBitmapCompactor(sampleBits = 16, maxBlockSize = 8)) { dut =>
      val patterns = Seq[BigInt](0x0000, 0x8000, 0x0001, 0x7e01, 0x0000)
      dut.io.out.ready.poke(true.B)
      pokeBlock(dut.io.in.bits, patterns, blockIndex = 5, last = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.bitmap.expect(0x0e.U)
      dut.io.out.bits.valueCount.expect(3.U)
      Seq(0x8000, 0x0001, 0x7e01, 0, 0, 0, 0, 0)
        .zipWithIndex.foreach { case (pattern, index) =>
          dut.io.out.bits.values(index).expect(pattern.U)
        }
    }
  }

  it should "canonicalize an all-zero partial block as an empty sparse prefix" in {
    test(new ZeroBitmapSplitter(sampleBits = 16, maxBlockSize = 8)) { dut =>
      val values = Seq.fill(5)(BigInt(0))
      dut.io.out.ready.poke(true.B)
      pokeBlock(dut.io.in.bits, values, blockIndex = 6, last = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.tag.itemCount.expect(5.U)
      dut.io.out.bits.raw.expect(false.B)
      dut.io.out.bits.bitmap.expect(0.U)
      dut.io.out.bits.valueCount.expect(0.U)
    }
  }

  it should "choose raw when an eight-bit sparse representation only ties" in {
    test(new ZeroBitmapSplitter(sampleBits = 8, maxBlockSize = 8)) { dut =>
      val values = Seq[BigInt](1, 2, 3, 0, 4, 5, 6, 7)
      dut.io.out.ready.poke(true.B)
      pokeBlock(dut.io.in.bits, values, blockIndex = 7, last = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.raw.expect(true.B)
      dut.io.out.bits.bitmap.expect(0.U)
      dut.io.out.bits.valueCount.expect(8.U)
      values.zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.values(index).expect(value.U)
      }
    }
  }

  it should "hold an all-zero joined partial block stable under backpressure" in {
    test(new ZeroBitmapJoiner(sampleBits = 16, maxBlockSize = 8)) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.bits.tag.frameId.poke(12.U)
      dut.io.in.bits.tag.blockIndex.poke(3.U)
      dut.io.in.bits.tag.itemCount.poke(5.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.raw.poke(false.B)
      dut.io.in.bits.bitmap.poke(0.U)
      dut.io.in.bits.valueCount.poke(0.U)
      dut.io.in.bits.values.foreach(_.poke(0.U))
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.tag.itemCount.expect(5.U)
      (0 until 5).foreach(index => dut.io.out.bits.samples(index).expect(0.U))
      def observedTag = (
        dut.io.out.bits.tag.frameId.peek().litValue,
        dut.io.out.bits.tag.blockIndex.peek().litValue,
        dut.io.out.bits.tag.itemCount.peek().litValue,
        dut.io.out.bits.tag.lastBlock.peek().litToBoolean
      )
      val heldTag = observedTag
      val heldSamples = (0 until 5).map(
        index => dut.io.out.bits.samples(index).peek().litValue
      )
      dut.clock.step(3)
      assert(observedTag == heldTag)
      assert((0 until 5).map(
        index => dut.io.out.bits.samples(index).peek().litValue
      ) == heldSamples)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
