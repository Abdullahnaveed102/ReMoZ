/*
 * ReMoZ | quantization | Binary64MulRneSpec
 *
 * - Match host IEEE binary64 products and retain stalled results.
 * - Match the exact multiply stage used by selected SZp quantization.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Directed, randomized, and elastic-pipeline checks for binary64 multiply. */
class Binary64MulRneSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary64MulRne"

  private def bits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) & ((BigInt(1) << 64) - 1)

  it should "match host IEEE binary64 products and retain stalled results" in {
    test(new Binary64MulRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      val random = new Random(0x4d554c36L)
      val directed = Seq(
        (0.0, -2.0), (-0.0, 2.0), (7.0, 3.0), (-7.0, 3.0),
        (java.lang.Double.MIN_NORMAL, 0.5),
        (java.lang.Double.MIN_VALUE, 2.0),
        (java.lang.Double.MAX_VALUE, 0.5)
      )
      val generated = (0 until 48).map { _ =>
        val left = math.scalb(random.nextDouble() * 2.0 - 1.0,
          random.nextInt(100) - 50)
        val right = math.scalb(random.nextDouble() * 2.0 - 1.0,
          random.nextInt(100) - 50)
        (left, right)
      }
      val requests = directed ++ generated
      val expected = requests.map { case (left, right) => bits(left * right) }
      val observed = ArrayBuffer.empty[BigInt]

      var sent = 0
      var cycle = 0
      while (observed.length < expected.length && cycle < 1000) {
        val sourceValid = sent < requests.length && cycle % 5 != 1
        val sinkReady = cycle % 7 != 3 && cycle % 7 != 4
        dut.io.in.valid.poke(sourceValid.B)
        if (sourceValid) {
          val (left, right) = requests(sent)
          dut.io.in.bits.lhsBits.poke(bits(left).U)
          dut.io.in.bits.rhsBits.poke(bits(right).U)
        }
        dut.io.out.ready.poke(sinkReady.B)
        val sourceFire = sourceValid && dut.io.in.ready.peek().litToBoolean
        val sinkFire = sinkReady && dut.io.out.valid.peek().litToBoolean
        if (sinkFire) observed += dut.io.out.bits.storedBits.peek().litValue
        if (sourceFire) sent += 1
        dut.clock.step()
        cycle += 1
      }
      assert(cycle < 1000, "binary64 multiplier stream did not terminate")
      assert(observed.toSeq == expected)
    }
  }

  it should "match the exact multiply stage used by selected SZp quantization" in {
    test(new Binary64MulRne) { dut =>
      val samples = Seq(0.1f, -1.25f, 3.5f, 100.0f, -100.0f, 1.0e-5f)
      val reciprocal = 1.0 / 0.001f.toDouble
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      samples.foreach { sample =>
        dut.io.in.bits.lhsBits.poke(bits(sample.toDouble).U)
        dut.io.in.bits.rhsBits.poke(bits(reciprocal).U)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
        dut.io.out.bits.storedBits.expect(bits(sample.toDouble * reciprocal).U)
        dut.clock.step()
      }
    }
  }

  it should "implement the contracted IEEE special-value and exception behavior" in {
    test(new Binary64MulRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      def multiply(lhs: BigInt, rhs: BigInt): (BigInt, BigInt) = {
        dut.io.in.bits.lhsBits.poke(lhs.U)
        dut.io.in.bits.rhsBits.poke(rhs.U)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 32) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 32, "binary64 special-value multiplication timed out")
        val result = dut.io.out.bits.storedBits.peek().litValue
        val flags = dut.io.out.bits.exceptionFlags.peek().litValue
        dut.clock.step()
        (result, flags)
      }

      val positiveInf = bits(Double.PositiveInfinity)
      val negativeInf = bits(Double.NegativeInfinity)
      val canonicalNaN = BigInt("7ff8000000000000", 16)
      val signalingNaN = BigInt("7ff0000000000001", 16)

      assert(multiply(positiveInf, bits(0.0)) == (canonicalNaN, BigInt(16)))
      assert(multiply(signalingNaN, bits(1.0)) == (canonicalNaN, BigInt(16)))
      assert(multiply(positiveInf, bits(-2.0)) == (negativeInf, BigInt(0)))
      assert(multiply(bits(Double.MaxValue), bits(2.0)) ==
        (positiveInf, BigInt(5)))
      assert(multiply(bits(java.lang.Double.MIN_VALUE), bits(0.5)) ==
        (bits(0.0), BigInt(3)))
      assert(multiply(bits(-0.0), bits(-2.0)) ==
        (bits(0.0), BigInt(0)))
    }
  }
}
