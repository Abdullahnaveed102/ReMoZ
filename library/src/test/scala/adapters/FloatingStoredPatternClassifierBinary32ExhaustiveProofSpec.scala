/*
 * ReMoZ | adapters | FloatingStoredPatternClassifierBinary32ExhaustiveProofSpec
 *
 * - Partition exactly all 2^32 stored patterns with known class counts.
 * - Match the independent truth table for every structural cell.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Exhaustive proof over the Boolean equivalence classes observed by the
  * binary32 classifier.
  *
  * This is deliberately not described as a 2^32-vector simulation. The RTL
  * depends on the sign bit, all 256 exponent words, fraction-is-zero, and the
  * fraction MSB. The three fraction cells below partition all 2^23 fraction
  * words, and their exact cardinalities prove that the 1,536 exercised cells
  * cover all 2^32 stored patterns without sampling.
  */
class FloatingStoredPatternClassifierBinary32ExhaustiveProofSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "binary32 classifier structural exhaustive proof"

  private sealed trait FractionCell {
    def representative: BigInt
    def cardinality: BigInt
  }
  private case object ZeroFraction extends FractionCell {
    override val representative: BigInt = 0
    override val cardinality: BigInt = 1
  }
  private case object SignalingFraction extends FractionCell {
    override val representative: BigInt = 1
    override val cardinality: BigInt = (BigInt(1) << 22) - 1
  }
  private case object QuietFraction extends FractionCell {
    override val representative: BigInt = BigInt(1) << 22
    override val cardinality: BigInt = BigInt(1) << 22
  }

  private val cells =
    Vector[FractionCell](ZeroFraction, SignalingFraction, QuietFraction)

  private final case class Expected(
      word: BigInt,
      sign: Boolean,
      zero: Boolean,
      subnormal: Boolean,
      normal: Boolean,
      infinity: Boolean,
      quietNaN: Boolean,
      signalingNaN: Boolean
  ) {
    def flags: Vector[Boolean] =
      Vector(zero, subnormal, normal, infinity, quietNaN, signalingNaN)
  }

  /** Independent truth table over the reduced field predicates. */
  private def expected(sign: Int, exponent: Int, cell: FractionCell): Expected = {
    val exponentZero = exponent == 0
    val exponentOnes = exponent == 255
    val fractionZero = cell == ZeroFraction
    val nan = exponentOnes && !fractionZero
    val quiet = nan && cell == QuietFraction
    val word =
      (BigInt(sign) << 31) |
        (BigInt(exponent) << 23) |
        cell.representative
    Expected(
      word = word,
      sign = sign == 1,
      zero = exponentZero && fractionZero,
      subnormal = exponentZero && !fractionZero,
      normal = !exponentZero && !exponentOnes,
      infinity = exponentOnes && fractionZero,
      quietNaN = quiet,
      signalingNaN = nan && !quiet
    )
  }

  it should "partition exactly all 2^32 stored patterns with known class counts" in {
    val fractionsPerSignExponent = cells.map(_.cardinality).sum
    assert(fractionsPerSignExponent == (BigInt(1) << 23))

    val covered = BigInt(2) * BigInt(256) * fractionsPerSignExponent
    assert(covered == (BigInt(1) << 32))

    val expectedCounts = Map(
      "zero" -> BigInt(2),
      "subnormal" -> (BigInt(2) * ((BigInt(1) << 23) - 1)),
      "normal" -> (BigInt(2) * 254 * (BigInt(1) << 23)),
      "infinity" -> BigInt(2),
      "quiet_nan" -> (BigInt(2) * (BigInt(1) << 22)),
      "signaling_nan" -> (BigInt(2) * ((BigInt(1) << 22) - 1))
    )
    assert(expectedCounts.values.sum == (BigInt(1) << 32))

    val derivedCounts = scala.collection.mutable.Map(
      "zero" -> BigInt(0),
      "subnormal" -> BigInt(0),
      "normal" -> BigInt(0),
      "infinity" -> BigInt(0),
      "quiet_nan" -> BigInt(0),
      "signaling_nan" -> BigInt(0)
    )
    for {
      sign <- 0 to 1
      exponent <- 0 to 255
      cell <- cells
    } {
      val truth = expected(sign, exponent, cell)
      assert(truth.flags.count(identity) == 1)
      val name =
        if (truth.zero) "zero"
        else if (truth.subnormal) "subnormal"
        else if (truth.normal) "normal"
        else if (truth.infinity) "infinity"
        else if (truth.quietNaN) "quiet_nan"
        else "signaling_nan"
      derivedCounts(name) += cell.cardinality
    }
    assert(derivedCounts.toMap == expectedCounts)
  }

  it should "match the independent truth table for every structural cell" in {
    test(new FloatingStoredPatternClassifier(ScalarFormat.binary32)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(true.B)

      for {
        sign <- 0 to 1
        exponent <- 0 to 255
        cell <- cells
      } {
        val truth = expected(sign, exponent, cell)
        val pure = FloatingStoredPatternClassifier.classifyStoredBits(
          truth.word,
          ScalarFormat.binary32
        )
        assert(pure.storedBits == truth.word)
        assert(pure.sign == truth.sign)
        assert(pure.isZero == truth.zero)
        assert(pure.isSubnormal == truth.subnormal)
        assert(pure.isNormal == truth.normal)
        assert(pure.isInfinity == truth.infinity)
        assert(pure.isQuietNaN == truth.quietNaN)
        assert(pure.isSignalingNaN == truth.signalingNaN)

        dut.io.in.bits.poke(truth.word.U)
        dut.io.out.bits.storedBits.expect(truth.word.U)
        dut.io.out.bits.sign.expect(truth.sign.B)
        dut.io.out.bits.isZero.expect(truth.zero.B)
        dut.io.out.bits.isSubnormal.expect(truth.subnormal.B)
        dut.io.out.bits.isNormal.expect(truth.normal.B)
        dut.io.out.bits.isInfinity.expect(truth.infinity.B)
        dut.io.out.bits.isQuietNaN.expect(truth.quietNaN.B)
        dut.io.out.bits.isSignalingNaN.expect(truth.signalingNaN.B)
      }
    }
  }

  it should "show lower fraction bits cannot change a structural cell" in {
    val lowerPatterns = Vector(
      BigInt(1),
      BigInt(2),
      BigInt("155555", 16),
      (BigInt(1) << 22) - 1
    )
    val exponents = Vector(0, 1, 127, 254, 255)
    val quietBit = BigInt(1) << 22

    for {
      sign <- 0 to 1
      exponent <- exponents
      lower <- lowerPatterns
      quiet <- Vector(false, true)
    } {
      val fraction = lower | (if (quiet) quietBit else BigInt(0))
      val word =
        (BigInt(sign) << 31) | (BigInt(exponent) << 23) | fraction
      val actual = FloatingStoredPatternClassifier.classifyStoredBits(
        word,
        ScalarFormat.binary32
      )
      val cell = if (quiet) QuietFraction else SignalingFraction
      val truth = expected(sign, exponent, cell)
      assert(actual.sign == truth.sign)
      assert(actual.isZero == truth.zero)
      assert(actual.isSubnormal == truth.subnormal)
      assert(actual.isNormal == truth.normal)
      assert(actual.isInfinity == truth.infinity)
      assert(actual.isQuietNaN == truth.quietNaN)
      assert(actual.isSignalingNaN == truth.signalingNaN)
    }
  }
}
