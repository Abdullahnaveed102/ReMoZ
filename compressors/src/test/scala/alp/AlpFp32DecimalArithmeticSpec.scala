/*
 * ReMoZ | alp | AlpFp32DecimalArithmeticSpec
 *
 * - Reconstruct signed integers in the pinned operation order.
 * - Match pinned ALP candidate arithmetic and exception decisions.
 */

package modularhwcomp.families.alp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private object AlpFp32DecimalOracle {
  def float(bits: Long): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)
  def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL
  def multiply(lhs: Long, rhs: Long): Long =
    bits(float(lhs) * float(rhs))
  def add(lhs: Long, rhs: Long): Long =
    bits(float(lhs) + float(rhs))
  def subtract(lhs: Long, rhs: Long): Long =
    bits(float(lhs) - float(rhs))

  val exponents: Vector[Long] =
    AlpFp32DecimalConstants.exponentBits.map(_.longValue)
  val fractions: Vector[Long] =
    AlpFp32DecimalConstants.fractionBits.map(_.longValue)
  val factors: Vector[Long] =
    AlpFp32DecimalConstants.factorBits.map(_.longValue)
  val magic: Long = AlpFp32DecimalConstants.magicBits.longValue

  def reconstruct(encoded: Int, factor: Int, exponent: Int): Long = {
    val integerAsFloat = bits(encoded.toFloat)
    multiply(multiply(integerAsFloat, factors(factor)), fractions(exponent))
  }

  final case class Encoded(
      encodedBits: Long,
      reconstructedBits: Long,
      exception: Boolean)

  def encode(storedBits: Long, factor: Int, exponent: Int): Encoded = {
    val raw = storedBits & 0xffffffffL
    val special =
      ((raw >>> 23) & 0xffL) == 0xffL || raw == 0x80000000L
    if (special) return Encoded(0L, 0L, exception = true)

    val scaled = multiply(
      multiply(raw, exponents(exponent)),
      fractions(factor))
    val scaledValue = float(scaled)
    if (!java.lang.Float.isFinite(scaledValue))
      return Encoded(0L, 0L, exception = true)
    val rounded = subtract(add(scaled, magic), magic)
    val roundedValue = float(rounded)
    if (!java.lang.Float.isFinite(roundedValue) ||
        roundedValue < -2147483648.0f ||
        roundedValue >= 2147483648.0f)
      return Encoded(0L, 0L, exception = true)

    val encoded = roundedValue.toInt
    val reconstructed = reconstruct(encoded, factor, exponent)
    Encoded(
      encoded.toLong & 0xffffffffL,
      reconstructed,
      float(reconstructed) != float(raw))
  }
}

class AlpFp32DecimalArithmeticSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ALP FP32 decimal arithmetic"

  private def transactReconstructor(
      dut: AlpFp32DecimalReconstructor,
      encoded: Int,
      factor: Int,
      exponent: Int,
      valid: Boolean = true
  ): (Long, Int, Int, Boolean) = {
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 400) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 400)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.encodedBits.poke(
      (encoded.toLong & 0xffffffffL).U)
    dut.io.in.bits.factor.poke(factor.U)
    dut.io.in.bits.exponent.poke(exponent.U)
    dut.io.in.bits.isValid.poke(valid.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 400) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 400)
    val result = (
      dut.io.out.bits.storedBits.peek().litValue.longValue,
      dut.io.out.bits.factor.peek().litValue.toInt,
      dut.io.out.bits.exponent.peek().litValue.toInt,
      dut.io.out.bits.isValid.peek().litToBoolean
    )
    dut.clock.step()
    result
  }

  private def transactEncoder(
      dut: AlpFp32DecimalEncoder,
      storedBits: Long,
      factor: Int,
      exponent: Int,
      valid: Boolean = true,
      stallResult: Int = 0
  ): (Long, Long, Long, Int, Int, Boolean, Boolean) = {
    dut.io.out.ready.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1000)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.storedBits.poke((storedBits & 0xffffffffL).U)
    dut.io.in.bits.factor.poke(factor.U)
    dut.io.in.bits.exponent.poke(exponent.U)
    dut.io.in.bits.isValid.poke(valid.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1000)

    if (stallResult > 0) {
      dut.io.out.ready.poke(false.B)
      val held = (
        dut.io.out.bits.encodedBits.peek().litValue,
        dut.io.out.bits.reconstructedBits.peek().litValue,
        dut.io.out.bits.originalBits.peek().litValue,
        dut.io.out.bits.factor.peek().litValue,
        dut.io.out.bits.exponent.peek().litValue,
        dut.io.out.bits.isException.peek().litValue,
        dut.io.out.bits.isValid.peek().litValue
      )
      for (_ <- 0 until stallResult) {
        dut.clock.step()
        dut.io.out.valid.expect(true.B)
        assert(held == (
          dut.io.out.bits.encodedBits.peek().litValue,
          dut.io.out.bits.reconstructedBits.peek().litValue,
          dut.io.out.bits.originalBits.peek().litValue,
          dut.io.out.bits.factor.peek().litValue,
          dut.io.out.bits.exponent.peek().litValue,
          dut.io.out.bits.isException.peek().litValue,
          dut.io.out.bits.isValid.peek().litValue
        ))
      }
      dut.io.out.ready.poke(true.B)
    }

    val result = (
      dut.io.out.bits.encodedBits.peek().litValue.longValue,
      dut.io.out.bits.reconstructedBits.peek().litValue.longValue,
      dut.io.out.bits.originalBits.peek().litValue.longValue,
      dut.io.out.bits.factor.peek().litValue.toInt,
      dut.io.out.bits.exponent.peek().litValue.toInt,
      dut.io.out.bits.isException.peek().litToBoolean,
      dut.io.out.bits.isValid.peek().litToBoolean
    )
    dut.clock.step()
    result
  }

  it should "reconstruct signed integers in the pinned operation order" in {
    Seq(false, true).foreach { usePipelinedArithmetic =>
      test(new AlpFp32DecimalReconstructor(usePipelinedArithmetic)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      val requests = Seq(
        (-50, 7, 8),
        (0, 0, 0),
        (1, 0, 0),
        (-1, 0, 0),
        (1234567, 3, 6),
        (Int.MaxValue, 0, 0),
        (Int.MinValue, 0, 0)
      )
      requests.foreach { case (encoded, factor, exponent) =>
        val result =
          transactReconstructor(dut, encoded, factor, exponent)
        assert(result._1 ==
          AlpFp32DecimalOracle.reconstruct(encoded, factor, exponent))
        assert(result._2 == factor)
        assert(result._3 == exponent)
        assert(result._4)
      }

      val invalid = transactReconstructor(dut, 1, 10, 10)
      assert(invalid == (0L, 0, 0, false))
      val invalidOrder = transactReconstructor(dut, 1, 5, 4)
      assert(invalidOrder == (0L, 0, 0, false))
      }
    }
  }

  it should "match pinned ALP candidate arithmetic and exception decisions" in {
    Seq(false, true).foreach { usePipelinedArithmetic =>
      test(new AlpFp32DecimalEncoder(usePipelinedArithmetic)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      val random = new Random(0x414c5044L)
      val deterministic = Vector(
        0x00000000L,
        0x80000000L,
        0x3dcccccdL,
        0x3f800000L,
        0xbf800000L,
        0x40a00000L,
        0xc0a00000L,
        0x7f7fffffL,
        0xff7fffffL,
        0x7f800000L,
        0xff800000L,
        0x7fc12345L
      ).map(bits => (bits, 7, 8))
      val randomized = Vector.fill(40) {
        val value = (random.nextFloat() - 0.5f) * 200.0f
        val exponent = random.nextInt(11)
        val factor = random.nextInt(math.min(exponent, 9) + 1)
        (AlpFp32DecimalOracle.bits(value), factor, exponent)
      }

      (deterministic ++ randomized).zipWithIndex.foreach {
        case ((bits, factor, exponent), index) =>
          val expected =
            AlpFp32DecimalOracle.encode(bits, factor, exponent)
          val observed = transactEncoder(
            dut, bits, factor, exponent, stallResult =
              if (index == 3) 7 else 0)
          assert(observed._1 == expected.encodedBits,
            f"encoded mismatch for 0x$bits%08x f=$factor e=$exponent")
          assert(observed._2 == expected.reconstructedBits,
            f"reconstruction mismatch for 0x$bits%08x f=$factor e=$exponent")
          assert(observed._3 == (bits & 0xffffffffL))
          assert(observed._4 == factor)
          assert(observed._5 == exponent)
          assert(observed._6 == expected.exception)
          assert(observed._7)
      }
      }
    }
  }

  it should "separate malformed configuration from legal ALP exceptions" in {
    Seq(false, true).foreach { usePipelinedArithmetic =>
      test(new AlpFp32DecimalEncoder(usePipelinedArithmetic)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      val invalidFactor =
        transactEncoder(dut, 0x3f800000L, 10, 10)
      assert(invalidFactor == (0L, 0L, 0L, 0, 0, false, false))
      val invalidOrder =
        transactEncoder(dut, 0x3f800000L, 4, 3)
      assert(invalidOrder == (0L, 0L, 0L, 0, 0, false, false))
      val negativeZero =
        transactEncoder(dut, 0x80000000L, 0, 0)
      assert(negativeZero._3 == 0x80000000L)
      assert(negativeZero._6)
      assert(negativeZero._7)
      }
    }
  }
}
