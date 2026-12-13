/*
 * ReMoZ | adapters | FloatingStoredPatternClassifierSpec
 *
 * - Select only the audited layouts and define the fraction-MSB quiet bit.
 * - Exhaustively preserve and classify all 65,536 binary16 patterns.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.stage.ChiselStage
import chiseltest._
import modularhwcomp.api.ScalarFormat
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Independent field-decoding oracle; it does not call the production helper. */
private final case class OracleFloatingClassification(
    storedBits: BigInt,
    sign: Boolean,
    isZero: Boolean,
    isSubnormal: Boolean,
    isNormal: Boolean,
    isInfinity: Boolean,
    isQuietNaN: Boolean,
    isSignalingNaN: Boolean
) {
  def flags: Vector[Boolean] = Vector(
    isZero,
    isSubnormal,
    isNormal,
    isInfinity,
    isQuietNaN,
    isSignalingNaN
  )
}

private final case class OracleFloatingLayout(
    width: Int,
    exponentBits: Int,
    fractionBits: Int
)

class FloatingStoredPatternClassifierSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FloatingStoredPatternClassifier"

  private val supported = Vector[ScalarFormat](
    ScalarFormat.binary16,
    ScalarFormat.BFloat16,
    ScalarFormat.binary32
  )

  private def oracleLayout(format: ScalarFormat): OracleFloatingLayout =
    format match {
      case value if value == ScalarFormat.binary16 =>
        OracleFloatingLayout(16, 5, 10)
      case ScalarFormat.BFloat16 =>
        OracleFloatingLayout(16, 8, 7)
      case value if value == ScalarFormat.binary32 =>
        OracleFloatingLayout(32, 8, 23)
      case _ =>
        throw new IllegalArgumentException("unsupported oracle format")
    }

  /**
    * Independent mathematical decode. The quiet bit is the most-significant
    * stored fraction bit for all three audited layouts.
    */
  private def oracle(
      pattern: BigInt,
      format: ScalarFormat
  ): OracleFloatingClassification = {
    val layout = oracleLayout(format)
    val exponentMask = (BigInt(1) << layout.exponentBits) - 1
    val fractionMask = (BigInt(1) << layout.fractionBits) - 1
    val exponent = (pattern >> layout.fractionBits) & exponentMask
    val fraction = pattern & fractionMask
    val exponentZero = exponent == 0
    val exponentOnes = exponent == exponentMask
    val fractionZero = fraction == 0
    val isNaN = exponentOnes && !fractionZero
    val quietMask = BigInt(1) << (layout.fractionBits - 1)
    val quiet = isNaN && (fraction & quietMask) != 0

    OracleFloatingClassification(
      storedBits = pattern,
      sign = ((pattern >> (layout.width - 1)) & 1) != 0,
      isZero = exponentZero && fractionZero,
      isSubnormal = exponentZero && !fractionZero,
      isNormal = !exponentZero && !exponentOnes,
      isInfinity = exponentOnes && fractionZero,
      isQuietNaN = quiet,
      isSignalingNaN = isNaN && !quiet
    )
  }

  private def assertPure(
      actual: FloatingStoredPatternClassifier.Classification,
      expected: OracleFloatingClassification
  ): Unit = {
    assert(actual.storedBits == expected.storedBits)
    assert(actual.sign == expected.sign)
    assert(actual.isZero == expected.isZero)
    assert(actual.isSubnormal == expected.isSubnormal)
    assert(actual.isNormal == expected.isNormal)
    assert(actual.isInfinity == expected.isInfinity)
    assert(actual.isQuietNaN == expected.isQuietNaN)
    assert(actual.isSignalingNaN == expected.isSignalingNaN)
    assert(actual.classFlagCount == 1)
  }

  private def assertRtl(
      dut: FloatingStoredPatternClassifier,
      expected: OracleFloatingClassification
  ): Unit = {
    dut.io.out.bits.storedBits.expect(expected.storedBits.U)
    dut.io.out.bits.sign.expect(expected.sign.B)
    dut.io.out.bits.isZero.expect(expected.isZero.B)
    dut.io.out.bits.isSubnormal.expect(expected.isSubnormal.B)
    dut.io.out.bits.isNormal.expect(expected.isNormal.B)
    dut.io.out.bits.isInfinity.expect(expected.isInfinity.B)
    dut.io.out.bits.isQuietNaN.expect(expected.isQuietNaN.B)
    dut.io.out.bits.isSignalingNaN.expect(expected.isSignalingNaN.B)
    val observedCount = Vector(
      dut.io.out.bits.isZero,
      dut.io.out.bits.isSubnormal,
      dut.io.out.bits.isNormal,
      dut.io.out.bits.isInfinity,
      dut.io.out.bits.isQuietNaN,
      dut.io.out.bits.isSignalingNaN
    ).count(_.peek().litToBoolean)
    assert(observedCount == 1)
  }

  private def exercisePatterns(
      format: ScalarFormat,
      patterns: Iterable[BigInt]
  ): Unit = {
    test(new FloatingStoredPatternClassifier(format)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(true.B)

      patterns.foreach { pattern =>
        val expected = oracle(pattern, format)
        assert(expected.flags.count(identity) == 1)
        assertPure(
          FloatingStoredPatternClassifier.classifyStoredBits(pattern, format),
          expected
        )
        dut.io.in.bits.poke(pattern.U)
        dut.io.out.valid.expect(true.B)
        assertRtl(dut, expected)
      }
    }
  }

  it should "select only the audited layouts and define the fraction-MSB quiet bit" in {
    val expected = Vector(
      ScalarFormat.binary16 -> (16, 5, 10, 9),
      ScalarFormat.BFloat16 -> (16, 8, 7, 6),
      ScalarFormat.binary32 -> (32, 8, 23, 22)
    )

    expected.foreach { case (format, layout) =>
      val selected =
        FloatingStoredPatternClassifier.parameters(format).toOption.get
      assert(selected.sourceFormat == format)
      assert(selected.width == layout._1)
      assert(selected.exponentBits == layout._2)
      assert(selected.fractionBits == layout._3)
      assert(selected.quietBitIndex == layout._4)
      assert(selected.quietBitIndex == selected.fractionBits - 1)
      assert(selected.width ==
        1 + selected.exponentBits + selected.fractionBits)
      (new ChiselStage).emitChirrtl(
        new FloatingStoredPatternClassifier(format)
      )
    }

    val rejected = Vector[ScalarFormat](
      ScalarFormat.binary64,
      ScalarFormat.binary128,
      ScalarFormat.IeeeBinary(6, 9),
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.Fixed(16, 8, signed = true),
      ScalarFormat.Opaque(16, "test.unsupported-classification"),
      null.asInstanceOf[ScalarFormat]
    )
    rejected.foreach { format =>
      assert(FloatingStoredPatternClassifier.parameters(format).isLeft)
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FloatingStoredPatternClassifier(format)
        )
      }
    }

    assertThrows[IllegalArgumentException] {
      FloatingStoredPatternClassifier.classifyStoredBits(
        BigInt(-1),
        ScalarFormat.binary16
      )
    }
    assertThrows[IllegalArgumentException] {
      FloatingStoredPatternClassifier.classifyStoredBits(
        BigInt(1) << 16,
        ScalarFormat.binary16
      )
    }
    assertThrows[IllegalArgumentException] {
      FloatingStoredPatternClassifier.classifyStoredBits(
        null.asInstanceOf[BigInt],
        ScalarFormat.binary16
      )
    }
  }

  it should "exhaustively preserve and classify all 65,536 binary16 patterns" in {
    exercisePatterns(
      ScalarFormat.binary16,
      (0 until (1 << 16)).iterator.map(BigInt(_)).toVector
    )
  }

  it should "exhaustively preserve and classify all 65,536 bfloat16 patterns" in {
    exercisePatterns(
      ScalarFormat.BFloat16,
      (0 until (1 << 16)).iterator.map(BigInt(_)).toVector
    )
  }

  it should "classify binary32 boundaries and randomized patterns independently" in {
    val boundaries = Vector(
      BigInt("00000000", 16),
      BigInt("80000000", 16),
      BigInt("00000001", 16),
      BigInt("80000001", 16),
      BigInt("007fffff", 16),
      BigInt("807fffff", 16),
      BigInt("00800000", 16),
      BigInt("80800000", 16),
      BigInt("3f800000", 16),
      BigInt("bf800000", 16),
      BigInt("7f7fffff", 16),
      BigInt("ff7fffff", 16),
      BigInt("7f800000", 16),
      BigInt("ff800000", 16),
      BigInt("7f800001", 16),
      BigInt("7fbfffff", 16),
      BigInt("ff800001", 16),
      BigInt("7fc00000", 16),
      BigInt("ffc00000", 16),
      BigInt("7fffffff", 16),
      BigInt("ffffffff", 16)
    )
    val random = new Random(0x434c4153533332L)
    val randomized = Vector.fill(16384)(
      BigInt(random.nextInt().toLong & 0xffffffffL)
    )
    exercisePatterns(
      ScalarFormat.binary32,
      (boundaries ++ randomized).distinct
    )
  }

  it should "preserve one-for-one classification under randomized stalls" in {
    supported.zipWithIndex.foreach { case (format, formatIndex) =>
      val layout = oracleLayout(format)
      val mask = (BigInt(1) << layout.width) - 1
      val random = new Random(0x5354414c4cL + formatIndex)
      val values = (
        Vector(BigInt(0), mask, BigInt(1) << (layout.width - 1)) ++
          Vector.fill(512)(BigInt(random.nextLong()) & mask)
      ).distinct

      test(new FloatingStoredPatternClassifier(format)) { dut =>
        var sourceIndex = 0
        var sourceHolding = false
        var observed = 0
        var cycles = 0
        var held: Option[OracleFloatingClassification] = None

        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)

        while (observed < values.size && cycles < 20000) {
          if (
            !sourceHolding &&
            sourceIndex < values.size &&
            random.nextInt(3) != 0
          ) sourceHolding = true

          dut.io.in.valid.poke(sourceHolding.B)
          if (sourceIndex < values.size)
            dut.io.in.bits.poke(values(sourceIndex).U)

          val sinkReady = random.nextInt(4) != 0
          dut.io.out.ready.poke(sinkReady.B)
          dut.io.in.ready.expect(sinkReady.B)
          dut.io.out.valid.expect(sourceHolding.B)

          val inputFire =
            sourceHolding && dut.io.in.ready.peek().litToBoolean
          if (sourceHolding) {
            val expected = oracle(values(sourceIndex), format)
            held.foreach(previous => assert(previous == expected))
            assertRtl(dut, expected)
            if (!sinkReady) held = Some(expected)
            else {
              held = None
              observed += 1
            }
          }

          dut.clock.step()
          if (inputFire) {
            sourceIndex += 1
            sourceHolding = false
          }
          cycles += 1
        }

        assert(
          cycles < 20000 &&
            sourceIndex == values.size &&
            observed == values.size
        )
      }
    }
  }
}
