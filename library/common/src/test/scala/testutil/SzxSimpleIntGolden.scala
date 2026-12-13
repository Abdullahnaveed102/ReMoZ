/*
 * ReMoZ | testutil | SzxSimpleIntGolden
 *
 * Independent byte and reconstruction model of the local `SZx_simple_INT` format.
 * - Methods: unsignedLeb128, header, block.
 */

package modularhwcomp.testutil

/** Independent byte and reconstruction model of the local `SZx_simple_INT` format. */
object SzxSimpleIntGolden {
  private def littleEndian(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index => ((value >> (8 * index)) & 0xff).toInt)

  def unsignedLeb128(value: BigInt): Seq[Int] = {
    require(value >= 0)
    val bytes = scala.collection.mutable.ArrayBuffer.empty[Int]
    var remaining = value
    do {
      val payload = (remaining & 0x7f).toInt
      remaining >>= 7
      bytes += (if (remaining != 0) payload | 0x80 else payload)
    } while (remaining != 0)
    bytes.toSeq
  }

  def header(
      elementBits: Int,
      blockSize: Int,
      sourceItems: BigInt,
      quantStep: BigInt = 1
  ): Seq[Int] = {
    require(Seq(8, 16, 32).contains(elementBits))
    require(quantStep >= 1 && quantStep < (BigInt(1) << 32))
    Seq('Z', 'X', 'I', '1').map(_.toInt) ++
      Seq(elementBits) ++ littleEndian(quantStep, 4) ++
      littleEndian(blockSize, 8) ++ littleEndian(sourceItems, 8)
  }

  def block(values: Seq[BigInt], quantStep: BigInt = 1): Seq[Int] = {
    require(values.nonEmpty)
    require(quantStep >= 1 && quantStep < (BigInt(1) << 32))
    val minimum = values.min
    val maximum = values.max
    if (minimum == maximum) {
      Seq(0) ++ unsignedLeb128(values.size) ++ littleEndian(minimum, 4)
    } else {
      val codes = values.map(value => (value - minimum + quantStep / 2) / quantStep)
      val width = math.max(1, codes.max.bitLength)
      val payload = codes.zipWithIndex.foldLeft(BigInt(0)) {
        case (packed, (code, index)) => packed | (code << (index * width))
      }
      val payloadBytes = (values.size * width + 7) / 8
      Seq(1) ++ unsignedLeb128(values.size) ++ littleEndian(minimum, 4) ++
        Seq(width) ++ littleEndian(payload, payloadBytes)
    }
  }

  def compress(
      values: Seq[BigInt],
      elementBits: Int,
      blockSize: Int,
      quantStep: BigInt = 1
  ): Seq[Int] = {
    val limit = BigInt(1) << elementBits
    require(quantStep >= 1 && quantStep < (BigInt(1) << 32))
    require(values.forall(value => value >= 0 && value < limit))
    header(elementBits, blockSize, values.size, quantStep) ++
      values.grouped(blockSize).flatMap(block(_, quantStep))
  }

  /** Values produced by the paired C/hardware inverse, including format clamp. */
  def reconstruct(
      values: Seq[BigInt],
      elementBits: Int,
      blockSize: Int,
      quantStep: BigInt
  ): Seq[BigInt] = {
    val maximumFormatValue = (BigInt(1) << elementBits) - 1
    require(quantStep >= 1 && quantStep < (BigInt(1) << 32))
    values.grouped(blockSize).flatMap { blockValues =>
      val minimum = blockValues.min
      if (blockValues.forall(_ == minimum)) blockValues
      else blockValues.map { value =>
        val code = (value - minimum + quantStep / 2) / quantStep
        (minimum + code * quantStep).min(maximumFormatValue)
      }
    }.toSeq
  }
}
