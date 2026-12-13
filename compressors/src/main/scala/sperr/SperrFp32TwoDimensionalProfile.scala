/*
 * ReMoZ | sperr | SperrFp32TwoDimensionalProfile
 * Compile-time identity and exact binary64 constants for the selected
 * SPERR-FP32-2D-16x16-PWE profile.
 */

package modularhwcomp.families.sperr

/**
  * Compile-time identity and exact binary64 constants for the selected
  * SPERR-FP32-2D-16x16-PWE profile.
  *
  * These stored words are derived by the pinned v0.8.5 expressions in
  * `CDF97.h`; they are not substituted textbook CDF 9/7 coefficients. SPERR's
  * transform-level rule performs exactly one row/column level at length 16.
  * The error tolerance remains a runtime binary64 command; only the upstream
  * PWE multiplier 1.5 is fixed here.
  */
object SperrFp32TwoDimensionalProfile {
  val TileX: Int = 16
  val TileY: Int = 16
  val TileSamples: Int = TileX * TileY
  val TransformLevels: Int = 1
  val FileHeaderBytes: Int = 10
  val ConditionerHeaderBytes: Int = 17
  val SpeckHeaderBytes: Int = 9

  val AlphaBits: BigInt = BigInt("bff960ce676352c0", 16)
  val BetaBits: BigInt = BigInt("bfab2035c938c1f9", 16)
  val GammaBits: BigInt = BigInt("3fec40ceba5579b7", 16)
  val DeltaBits: BigInt = BigInt("3fdc626a9045727d", 16)
  val EpsilonBits: BigInt = BigInt("3ff264c795071559", 16)
  val InverseEpsilonBits: BigInt = BigInt("3febd5edf975cca4", 16)
  val PweQuantizationMultiplierBits: BigInt =
    BigInt("3ff8000000000000", 16)

  val AnalysisLiftingCoefficientBits: Vector[BigInt] =
    Vector(AlphaBits, BetaBits, GammaBits, DeltaBits)
  val SynthesisLiftingCoefficientBits: Vector[BigInt] =
    Vector(DeltaBits, GammaBits, BetaBits, AlphaBits)
}
