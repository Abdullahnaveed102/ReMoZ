/*
 * ReMoZ | testutil | ZfpGolden
 *
 * Independent fixed-width software model for the reversible zfp 1D lift.
 * - Methods: u32, forward, inverse.
 */

package modularhwcomp.testutil

/** Independent fixed-width software model for the reversible zfp 1D lift. */
object ZfpGolden {
  val Mask32: BigInt = (BigInt(1) << 32) - 1

  def u32(value: BigInt): BigInt = value & Mask32

  def forward(values: Seq[BigInt]): Seq[BigInt] = {
    require(values.size == 4)
    val x = u32(values(0))
    var y = u32(values(1))
    var z = u32(values(2))
    var w = u32(values(3))

    w = u32(w - z)
    z = u32(z - y)
    y = u32(y - x)
    w = u32(w - z)
    z = u32(z - y)
    w = u32(w - z)
    Seq(x, y, z, w)
  }

  def inverse(coefficients: Seq[BigInt]): Seq[BigInt] = {
    require(coefficients.size == 4)
    val x = u32(coefficients(0))
    var y = u32(coefficients(1))
    var z = u32(coefficients(2))
    var w = u32(coefficients(3))

    w = u32(w + z)
    z = u32(z + y)
    w = u32(w + z)
    y = u32(y + x)
    z = u32(z + y)
    w = u32(w + z)
    Seq(x, y, z, w)
  }
}
