/*
 * ReMoZ | testutil | ZfpCoefficientGolden
 *
 * Independent software model for zfp int32 negabinary and precision metadata.
 * - Methods: u32, map, unmap.
 */

package modularhwcomp.testutil

/** Independent software model for zfp int32 negabinary and precision metadata. */
object ZfpCoefficientGolden {
  val Mask32: BigInt = (BigInt(1) << 32) - 1
  val NegabinaryMask: BigInt = BigInt("aaaaaaaa", 16)

  def u32(value: BigInt): BigInt = value & Mask32

  def map(value: BigInt): BigInt =
    (u32(value + NegabinaryMask) ^ NegabinaryMask) & Mask32

  def unmap(value: BigInt): BigInt =
    u32((u32(value) ^ NegabinaryMask) - NegabinaryMask)

  def precision(coefficients: Seq[BigInt]): Int = {
    require(coefficients.size == 4)
    var combined = coefficients.map(u32).foldLeft(BigInt(0))(_ | _)
    if (combined == 0) {
      1
    } else {
      var trailingZeros = 0
      while ((combined & 1) == 0) {
        combined >>= 1
        trailingZeros += 1
      }
      32 - trailingZeros
    }
  }
}
