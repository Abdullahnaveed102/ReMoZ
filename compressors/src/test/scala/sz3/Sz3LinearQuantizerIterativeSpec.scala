/*
 * ReMoZ | sz3 | Sz3LinearQuantizerIterativeSpec
 *
 * - Match the independent model across bounds, extremes, and stalls.
 * - Sustain the documented 37-cycle no-stall initiation interval.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.Sz3IntConstants
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Checks exact baseline equivalence for the iterative-divider quantizer. */
class Sz3LinearQuantizerIterativeSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3LinearQuantizerIterative"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private final case class Expected(
      index: BigInt,
      reconstructed: BigInt,
      raw: Boolean
  )

  private def model(
      original: Int,
      predicted: Int,
      errorBound: BigInt
  ): Expected = {
    val originalWide = BigInt(original)
    val predictedWide = BigInt(predicted)
    val difference = originalWide - predictedWide
    val rawIndex = difference.abs / errorBound + 1
    val halfIndex = rawIndex / 2
    val displacement =
      if (difference < 0) -2 * halfIndex * errorBound
      else 2 * halfIndex * errorBound
    val candidate = predictedWide + displacement
    val safe =
      rawIndex < 65536 &&
        candidate >= Int.MinValue &&
        candidate <= Int.MaxValue &&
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

  it should "match the independent model across bounds, extremes, and stalls" in {
    test(new Sz3LinearQuantizerIterative) { dut =>
      val random = new Random(0x5335)
      val bounds =
        Seq[BigInt](1, 3, 65537, BigInt("4294967295"))
      val directed = Seq(
        10 -> 10,
        14 -> 10,
        6 -> 10,
        Int.MaxValue -> (Int.MaxValue - 4),
        Int.MaxValue -> Int.MinValue,
        Int.MinValue -> Int.MaxValue
      )

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      bounds.zipWithIndex.foreach { case (errorBound, frameIndex) =>
        val pairs = directed ++ Seq.fill(20)(
          random.nextInt() -> random.nextInt()
        )

        dut.io.cfg.bits.frameId.poke((70 + frameIndex).U)
        dut.io.cfg.bits.absErrorBound.poke(errorBound.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        pairs.zipWithIndex.foreach { case ((original, predicted), index) =>
          val expected = model(original, predicted, errorBound)
          val frameStart = index == 0
          val frameEnd = index == pairs.size - 1

          dut.io.in.bits.originalValue.poke(bits(original).U)
          dut.io.in.bits.predictedValue.poke(bits(predicted).U)
          dut.io.in.bits.frameStart.poke(frameStart.B)
          dut.io.in.bits.frameEnd.poke(frameEnd.B)
          dut.io.in.valid.poke(true.B)

          var acceptCycles = 0
          while (!dut.io.in.ready.peek().litToBoolean &&
              acceptCycles < 10) {
            dut.clock.step()
            acceptCycles += 1
          }
          assert(acceptCycles < 10)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)

          var observed = false
          var cycles = 0
          var stalledValue: Option[(BigInt, BigInt, Boolean)] = None
          while (!observed && cycles < 120) {
            val ready = random.nextBoolean()
            dut.io.out.ready.poke(ready.B)

            if (dut.io.out.valid.peek().litToBoolean) {
              val value = (
                dut.io.out.bits.quantIndex.peek().litValue,
                dut.io.out.bits.reconstructedValue.peek().litValue,
                dut.io.out.bits.unpredictable.peek().litToBoolean
              )
              stalledValue.foreach(previous => assert(previous == value))
              assert(value._1 == expected.index)
              assert(
                value._2 ==
                  (expected.reconstructed & BigInt("ffffffff", 16))
              )
              assert(value._3 == expected.raw)
              dut.io.out.bits.unpredictableValue.expect(
                (if (expected.raw) bits(original) else BigInt(0)).U
              )
              dut.io.out.bits.frameStart.expect(frameStart.B)
              dut.io.out.bits.frameEnd.expect(frameEnd.B)

              if (ready) observed = true
              else stalledValue = Some(value)
            }

            dut.clock.step()
            cycles += 1
          }
          assert(observed)
          dut.io.out.ready.poke(false.B)
        }

        dut.io.cfg.ready.expect(true.B)
      }
    }
  }

  it should "sustain the documented 37-cycle no-stall initiation interval" in {
    test(new Sz3LinearQuantizerIterative) { dut =>
      val values = Seq(10, 20, 30)
      val acceptedAt = scala.collection.mutable.ArrayBuffer.empty[Int]

      dut.io.cfg.bits.frameId.poke(80.U)
      dut.io.cfg.bits.absErrorBound.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sent = 0
      var received = 0
      var cycle = 0
      while (received < values.size && cycle < 160) {
        if (sent < values.size) {
          dut.io.in.bits.originalValue.poke(bits(values(sent)).U)
          dut.io.in.bits.predictedValue.poke(bits(values(sent)).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == values.size - 1).B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        val inFire =
          dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean

        if (inFire) acceptedAt += cycle
        if (outFire) {
          dut.io.out.bits.quantIndex.expect(
            Sz3IntConstants.QuantRadius.U
          )
          dut.io.out.bits.reconstructedValue.expect(
            bits(values(received)).U
          )
          received += 1
        }

        dut.clock.step()
        if (inFire) sent += 1
        cycle += 1
      }

      assert(sent == values.size)
      assert(received == values.size)
      assert(acceptedAt.size == values.size)
      assert(acceptedAt.sliding(2).forall(window =>
        window.length < 2 || window(1) - window(0) == 37))
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
