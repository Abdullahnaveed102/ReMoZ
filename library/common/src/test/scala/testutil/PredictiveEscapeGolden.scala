/*
 * ReMoZ | testutil | PredictiveEscapeGolden
 *
 * Independent integer model for the PEH1 semantic core tests.
 * - Methods: bitPattern, encode.
 */

package modularhwcomp.testutil

/** Independent integer model for the PEH1 semantic core tests. */
object PredictiveEscapeGolden {
  final case class Atom(code: Int, side: Option[BigInt], reconstructed: BigInt)

  def bitPattern(value: BigInt, bits: Int): BigInt =
    value & ((BigInt(1) << bits) - 1)

  def encode(
      samples: Seq[BigInt],
      bits: Int,
      signed: Boolean,
      errorBound: BigInt,
      restartInterval: Int
  ): Seq[Atom] = {
    require(samples.nonEmpty)
    require(errorBound > 0)
    require(restartInterval >= 1 && restartInterval <= samples.size)
    val minimum = if (signed) -(BigInt(1) << (bits - 1)) else BigInt(0)
    val maximum = if (signed) (BigInt(1) << (bits - 1)) - 1
      else (BigInt(1) << bits) - 1
    require(samples.forall(value => value >= minimum && value <= maximum))

    val step = 2 * errorBound + 1
    var previous = BigInt(0)
    samples.zipWithIndex.map { case (sample, index) =>
      val residual = sample - previous
      val magnitude = residual.abs
      val quotientMagnitude = (magnitude + errorBound) / step
      val quotient = if (residual < 0) -quotientMagnitude else quotientMagnitude
      val candidate = previous + quotient * step
      val escape = index % restartInterval == 0 ||
        quotient < -63 || quotient > 63 ||
        candidate < minimum || candidate > maximum ||
        (sample - candidate).abs > errorBound
      val reconstructed = if (escape) sample else candidate
      previous = reconstructed
      Atom(
        if (escape) 0 else (quotient + 64).toInt,
        if (escape) Some(sample) else None,
        reconstructed
      )
    }
  }
}
