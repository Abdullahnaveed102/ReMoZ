/*
 * ReMoZ | testutil | SparseMapGolden
 *
 * Independent byte model for the lossless `SPM1` format.
 * - Methods: header, block, compress.
 */

package modularhwcomp.testutil

/** Independent byte model for the lossless `SPM1` format. */
object SparseMapGolden {
  private def littleEndian(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index => ((value >> (8 * index)) & 0xff).toInt)

  def header(
      elementBits: Int,
      blockSize: Int,
      sourceItems: BigInt,
      signed: Boolean = false
  ): Seq[Int] = {
    require(Seq(8, 16, 32).contains(elementBits))
    require(blockSize >= 1 && blockSize <= 255)
    Seq('S', 'P', 'M', '1').map(_.toInt) ++
      Seq(elementBits, blockSize, if (signed) 1 else 0, 0) ++
      littleEndian(sourceItems, 8)
  }

  def block(values: Seq[BigInt], elementBits: Int): Seq[Int] = {
    require(values.nonEmpty && values.size <= 255)
    val sampleBytes = elementBits / 8
    val bitmapBytes = (values.size + 7) / 8
    val bitmap = values.zipWithIndex.foldLeft(BigInt(0)) {
      case (bits, (value, index)) =>
        if (value != 0) bits | (BigInt(1) << index) else bits
    }
    val nonzeros = values.filter(_ != 0)
    val sparseBodyBytes = bitmapBytes + nonzeros.size * sampleBytes
    val rawBodyBytes = values.size * sampleBytes

    if (sparseBodyBytes < rawBodyBytes) {
      Seq(1, values.size) ++ littleEndian(bitmap, bitmapBytes) ++
        nonzeros.flatMap(value => littleEndian(value, sampleBytes))
    } else {
      Seq(0, values.size) ++
        values.flatMap(value => littleEndian(value, sampleBytes))
    }
  }

  def compress(
      values: Seq[BigInt],
      elementBits: Int,
      blockSize: Int,
      signed: Boolean = false
  ): Seq[Int] = {
    val limit = BigInt(1) << elementBits
    require(values.forall(value => value >= 0 && value < limit))
    header(elementBits, blockSize, values.size, signed) ++
      values.grouped(blockSize).flatMap(block(_, elementBits))
  }
}
