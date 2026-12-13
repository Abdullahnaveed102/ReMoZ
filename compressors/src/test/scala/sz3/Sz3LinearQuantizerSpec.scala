/*
 * ReMoZ | sz3 | Sz3LinearQuantizerSpec
 *
 * - Match safe C vectors and route unsafe arithmetic to the side stream.
 * - Match an independent widened model across runtime bounds.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/**
  * Checks local-C safe-domain vectors, backpressure, and widened overflow
  * handling for the first SZ3 integer feedback quantizer.
  */
class Sz3LinearQuantizerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3LinearQuantizer"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  it should "match safe C vectors and route unsafe arithmetic to the side stream" in {
    test(new Sz3LinearQuantizer) { dut =>
      final case class Vector(
          original: Int,
          predicted: Int,
          index: Int,
          reconstructed: Int,
          unpredictable: Boolean
      )

      val vectors = Seq(
        Vector(10, 10, 32768, 10, unpredictable = false),
        Vector(12, 10, 32768, 10, unpredictable = false),
        Vector(14, 10, 32769, 16, unpredictable = false),
        Vector(6, 10, 32767, 4, unpredictable = false),
        // The local C reference overflows this reconstruction. The bounded
        // hardware contract preserves the error promise by storing it raw.
        Vector(Int.MaxValue, Int.MaxValue - 4, 0, Int.MaxValue, unpredictable = true),
        Vector(Int.MaxValue, Int.MinValue, 0, Int.MaxValue, unpredictable = true),
        Vector(Int.MinValue, Int.MaxValue, 0, Int.MinValue, unpredictable = true)
      )
      val random = new Random(0x5331)

      dut.io.cfg.bits.frameId.poke(41.U)
      dut.io.cfg.bits.absErrorBound.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var receiveIndex = 0
      var holding = false
      var cycles = 0
      while (receiveIndex < vectors.size && cycles < 500) {
        if (!holding && sendIndex < vectors.size && random.nextBoolean()) {
          holding = true
        }
        if (holding) {
          val current = vectors(sendIndex)
          dut.io.in.bits.originalValue.poke(bits(current.original).U)
          dut.io.in.bits.predictedValue.poke(bits(current.predicted).U)
          dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((sendIndex == vectors.size - 1).B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire =
          dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        assert(inFire == outFire, "the combinational quantizer must transfer atomically")

        if (outFire) {
          val expected = vectors(receiveIndex)
          dut.io.out.bits.quantIndex.expect(expected.index.U)
          dut.io.out.bits.reconstructedValue.expect(bits(expected.reconstructed).U)
          dut.io.out.bits.unpredictable.expect(expected.unpredictable.B)
          dut.io.out.bits.unpredictableValue.expect(
            (if (expected.unpredictable) bits(expected.original) else BigInt(0)).U
          )
          dut.io.out.bits.frameStart.expect((receiveIndex == 0).B)
          dut.io.out.bits.frameEnd.expect((receiveIndex == vectors.size - 1).B)
          receiveIndex += 1
        }

        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 500)
      assert(sendIndex == vectors.size)
      assert(receiveIndex == vectors.size)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "match an independent widened model across runtime bounds" in {
    test(new Sz3LinearQuantizer) { dut =>
      final case class Expected(index: BigInt, reconstructed: BigInt, raw: Boolean)

      def model(original: Int, predicted: Int, errorBound: BigInt): Expected = {
        val originalWide = BigInt(original)
        val predictedWide = BigInt(predicted)
        val difference = originalWide - predictedWide
        val rawIndex = difference.abs / errorBound + 1
        val halfIndex = rawIndex / 2
        val displacement =
          if (difference < 0) -2 * halfIndex * errorBound
          else 2 * halfIndex * errorBound
        val candidate = predictedWide + displacement
        val safe = rawIndex < 65536 &&
          candidate >= Int.MinValue && candidate <= Int.MaxValue &&
          (candidate - originalWide).abs <= errorBound
        if (safe) {
          val shifted =
            if (difference < 0) BigInt(32768) - halfIndex
            else BigInt(32768) + halfIndex
          Expected(shifted, candidate, raw = false)
        } else {
          Expected(0, originalWide, raw = true)
        }
      }

      val random = new Random(0x5334)
      val bounds = Seq[BigInt](1, 5, 65537, BigInt("4294967295"))
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)

      bounds.zipWithIndex.foreach { case (errorBound, frameIndex) =>
        val pairs = Seq.fill(60)((random.nextInt(), random.nextInt()))
        dut.io.cfg.bits.frameId.poke((50 + frameIndex).U)
        dut.io.cfg.bits.absErrorBound.poke(errorBound.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        pairs.zipWithIndex.foreach { case ((original, predicted), index) =>
          val expected = model(original, predicted, errorBound)
          dut.io.in.bits.originalValue.poke(bits(original).U)
          dut.io.in.bits.predictedValue.poke(bits(predicted).U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == pairs.size - 1).B)
          dut.io.in.valid.poke(true.B)

          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.quantIndex.expect(expected.index.U)
          dut.io.out.bits.reconstructedValue.expect(
            (expected.reconstructed & BigInt("ffffffff", 16)).U)
          dut.io.out.bits.unpredictable.expect(expected.raw.B)
          dut.io.out.bits.unpredictableValue.expect(
            (if (expected.raw) bits(original) else BigInt(0)).U)
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
        dut.io.cfg.ready.expect(true.B)
      }
    }
  }
}
