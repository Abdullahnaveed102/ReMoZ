/*
 * ReMoZ | testutil | BlockDeltaPackGolden
 *
 * Independent byte model for the exact restartable `BDP1` format.
 * - Methods: header, block, nMinusOneHeader.
 */

package modularhwcomp.testutil

/** Independent byte model for the exact restartable `BDP1` format. */
object BlockDeltaPackGolden {
  private def littleEndian(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index => ((value >> (8 * index)) & 0xff).toInt)

  private def interpreted(raw: BigInt, bits: Int, signed: Boolean): BigInt = {
    val modulus = BigInt(1) << bits
    if (signed && raw >= (BigInt(1) << (bits - 1))) raw - modulus else raw
  }

  private def zigzag(delta: BigInt, codeBits: Int): BigInt =
    (delta << 1) ^ (delta >> (codeBits - 1))

  def header(
      elementBits: Int,
      blockSize: Int,
      sourceItems: BigInt,
      signed: Boolean = false
  ): Seq[Int] = {
    require(Seq(8, 16, 32).contains(elementBits))
    require(blockSize >= 1 && blockSize <= 255)
    Seq('B', 'D', 'P', '1').map(_.toInt) ++
      Seq(elementBits, blockSize, if (signed) 1 else 0, 0) ++
      littleEndian(sourceItems, 8)
  }

  def block(
      rawValues: Seq[BigInt],
      elementBits: Int,
      signed: Boolean = false
  ): Seq[Int] = {
    require(rawValues.nonEmpty && rawValues.size <= 255)
    val modulus = BigInt(1) << elementBits
    require(rawValues.forall(value => value >= 0 && value < modulus))
    val codeBits = elementBits + 1
    val values = rawValues.map(interpreted(_, elementBits, signed))
    val codes = BigInt(0) +: values.sliding(2).map { pair =>
      zigzag(pair(1) - pair(0), codeBits)
    }.toSeq
    val bitWidth = codes.map(_.bitLength).max
    val payload = codes.zipWithIndex.foldLeft(BigInt(0)) {
      case (packed, (code, index)) => packed | (code << (index * bitWidth))
    }
    val payloadBytes = (rawValues.size * bitWidth + 7) / 8

    Seq(rawValues.size, bitWidth) ++
      littleEndian(rawValues.head, elementBits / 8) ++
      littleEndian(payload, payloadBytes)
  }

  /** Independent byte model for BDN1: the anchor lane has no payload code. */
  def nMinusOneHeader(
      elementBits: Int,
      blockSize: Int,
      sourceItems: BigInt,
      signed: Boolean = false
  ): Seq[Int] = {
    require(Seq(8, 16, 32).contains(elementBits))
    require(blockSize >= 1 && blockSize <= 255)
    Seq('B', 'D', 'N', '1').map(_.toInt) ++
      Seq(elementBits, blockSize, if (signed) 1 else 0, 0) ++
      littleEndian(sourceItems, 8)
  }

  def nMinusOneBlock(
      rawValues: Seq[BigInt],
      elementBits: Int,
      signed: Boolean = false
  ): Seq[Int] = {
    require(rawValues.nonEmpty && rawValues.size <= 255)
    val modulus = BigInt(1) << elementBits
    require(rawValues.forall(value => value >= 0 && value < modulus))
    val codeBits = elementBits + 1
    val values = rawValues.map(interpreted(_, elementBits, signed))
    val codes = values.sliding(2).filter(_.size == 2).map { pair =>
      zigzag(pair(1) - pair(0), codeBits)
    }.toSeq
    val bitWidth = codes.map(_.bitLength).foldLeft(0)(_ max _)
    val payload = codes.zipWithIndex.foldLeft(BigInt(0)) {
      case (packed, (code, index)) => packed | (code << (index * bitWidth))
    }
    val payloadBytes = (codes.size * bitWidth + 7) / 8

    Seq(rawValues.size, bitWidth) ++
      littleEndian(rawValues.head, elementBits / 8) ++
      littleEndian(payload, payloadBytes)
  }

  def compressNMinusOne(
      rawValues: Seq[BigInt],
      elementBits: Int,
      blockSize: Int,
      signed: Boolean = false
  ): Seq[Int] = {
    val modulus = BigInt(1) << elementBits
    require(rawValues.forall(value => value >= 0 && value < modulus))
    nMinusOneHeader(elementBits, blockSize, rawValues.size, signed) ++
      rawValues.grouped(blockSize).flatMap(
        nMinusOneBlock(_, elementBits, signed))
  }
  def compress(
      rawValues: Seq[BigInt],
      elementBits: Int,
      blockSize: Int,
      signed: Boolean = false
  ): Seq[Int] = {
    val modulus = BigInt(1) << elementBits
    require(rawValues.forall(value => value >= 0 && value < modulus))
    header(elementBits, blockSize, rawValues.size, signed) ++
      rawValues.grouped(blockSize).flatMap(block(_, elementBits, signed))
  }
}
