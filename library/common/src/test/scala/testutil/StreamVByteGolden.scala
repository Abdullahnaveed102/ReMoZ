/*
 * ReMoZ | testutil | StreamVByteGolden
 *
 * Independent software model of the local project StreamVByte integer format.
 * - Methods: valueCode, groups, header.
 */

package modularhwcomp.testutil

/** Independent software model of the local project StreamVByte integer format. */
object StreamVByteGolden {
  final case class Group(
      key: Int,
      payload: BigInt,
      payloadBytes: Seq[Int],
      nValues: Int,
      frameStart: Boolean,
      frameEnd: Boolean
  ) {
    val nBytes: Int = payloadBytes.size
  }

  def valueCode(value: BigInt): Int = {
    require(value >= 0 && value <= BigInt("ffffffff", 16))
    if (value < (BigInt(1) << 8)) 0
    else if (value < (BigInt(1) << 16)) 1
    else if (value < (BigInt(1) << 24)) 2
    else 3
  }

  def groups(values: Seq[BigInt], valueBits: Int): Seq[Group] = {
    require(Seq(16, 32).contains(valueBits))
    val limit = BigInt(1) << valueBits
    require(values.forall(value => value >= 0 && value < limit))

    val chunks = values.grouped(4).toSeq
    chunks.zipWithIndex.map { case (chunk, groupIndex) =>
      val codes = chunk.map(valueCode)
      val key = codes.zipWithIndex.map { case (code, index) =>
        code << (2 * index)
      }.foldLeft(0)(_ | _)
      val bytes = chunk.zip(codes).flatMap { case (value, code) =>
        (0 to code).map(index => ((value >> (8 * index)) & 0xff).toInt)
      }
      val payload = bytes.zipWithIndex.map { case (byte, index) =>
        BigInt(byte) << (8 * index)
      }.foldLeft(BigInt(0))(_ | _)
      Group(
        key,
        payload,
        bytes,
        chunk.size,
        frameStart = groupIndex == 0,
        frameEnd = groupIndex == chunks.size - 1
      )
    }
  }

  def header(valueBits: Int, count: BigInt): Seq[Int] = {
    require(Seq(16, 32).contains(valueBits))
    Seq('S', 'V', 'B', 'I').map(_.toInt) ++ Seq(1, valueBits, 0, 0) ++
      (0 until 8).map(index => ((count >> (8 * index)) & 0xff).toInt)
  }

  def body(values: Seq[BigInt], valueBits: Int): Seq[Int] = {
    val encoded = groups(values, valueBits)
    encoded.map(_.key) ++ encoded.flatMap(_.payloadBytes)
  }

  def file(values: Seq[BigInt], valueBits: Int): Seq[Int] =
    header(valueBits, values.size) ++ body(values, valueBits)
}
