/*
 * ReMoZ | sperr | SperrFp32TwoDimensionalProfileSpec
 *
 * - Use the exact v0.8.5 CDF expressions and one 16-point level.
 * - Keep the PWE tolerance runtime while locking only q equals 1.5t.
 */

package modularhwcomp.families.sperr

import org.scalatest.flatspec.AnyFlatSpec

/** Locks the selected SPERR profile to the pinned upstream constants. */
class SperrFp32TwoDimensionalProfileSpec extends AnyFlatSpec {
  behavior of "SPERR FP32 2-D selected profile"

  private def bits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) &
      ((BigInt(1) << 64) - 1)

  it should "use the exact v0.8.5 CDF expressions and one 16-point level" in {
    val h = Vector(
      0.602949018236, 0.266864118443, -0.078223266529,
      -0.016864118443, 0.026748757411)
    val r0 = h(0) - 2.0 * h(4) * h(1) / h(3)
    val r1 = h(2) - h(4) - h(4) * h(1) / h(3)
    val s0 = h(1) - h(3) - h(3) * r0 / r1
    val t0 = h(0) - 2.0 * (h(2) - h(4))
    val expected = Vector(
      h(4) / h(3), h(3) / r1, r1 / s0, s0 / t0,
      math.sqrt(2.0) * t0, 1.0 / (math.sqrt(2.0) * t0))
    val observed = Vector(
      SperrFp32TwoDimensionalProfile.AlphaBits,
      SperrFp32TwoDimensionalProfile.BetaBits,
      SperrFp32TwoDimensionalProfile.GammaBits,
      SperrFp32TwoDimensionalProfile.DeltaBits,
      SperrFp32TwoDimensionalProfile.EpsilonBits,
      SperrFp32TwoDimensionalProfile.InverseEpsilonBits)
    assert(observed == expected.map(bits))
    assert(SperrFp32TwoDimensionalProfile.TileSamples == 256)
    assert(SperrFp32TwoDimensionalProfile.TransformLevels == 1)
  }

  it should "keep the PWE tolerance runtime while locking only q equals 1.5t" in {
    assert(SperrFp32TwoDimensionalProfile.PweQuantizationMultiplierBits ==
      bits(1.5))
    assert(SperrFp32TwoDimensionalProfile.FileHeaderBytes == 10)
    assert(SperrFp32TwoDimensionalProfile.ConditionerHeaderBytes == 17)
    assert(SperrFp32TwoDimensionalProfile.SpeckHeaderBytes == 9)
  }
}
