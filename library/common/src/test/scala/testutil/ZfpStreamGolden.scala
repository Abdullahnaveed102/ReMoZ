/*
 * ReMoZ | testutil | ZfpStreamGolden
 *
 * Independent whole-record model of zfp's contiguous 64-bit LSB stream.
 * - Methods: recordField, packFields, packRecords.
 */

package modularhwcomp.testutil

/** Independent whole-record model of zfp's contiguous 64-bit LSB stream. */
object ZfpStreamGolden {
  final case class Field(data: BigInt, bitCount: Int, frameStart: Boolean, frameEnd: Boolean)
  final case class Word(data: BigInt, validBits: Int, frameStart: Boolean, frameEnd: Boolean)

  private val WordMask = (BigInt(1) << 64) - 1

  def recordField(
      record: ZfpEmbeddedGolden.Record,
      blockIndex: Int,
      lastBlock: Boolean
  ): Field = {
    require(record.precisionCode >= 0 && record.precisionCode <= 31)
    require(record.payloadBitCount >= 1 &&
      record.payloadBitCount <= ZfpEmbeddedGolden.MaxPayloadBits)
    Field(
      data = (record.payload << 5) | record.precisionCode,
      bitCount = record.payloadBitCount + 5,
      frameStart = blockIndex == 0,
      frameEnd = lastBlock
    )
  }

  /** Pack fields without inserting padding between fields. */
  def packFields(fields: Seq[Field]): Seq[Word] = {
    require(fields.nonEmpty)
    val words = Vector.newBuilder[Word]
    var frameData = BigInt(0)
    var frameBits = 0
    var frameOpen = false

    fields.foreach { field =>
      require(field.bitCount >= 1)
      require((field.data >> field.bitCount) == 0)
      require(field.frameStart == !frameOpen)
      frameOpen = true
      frameData |= field.data << frameBits
      frameBits += field.bitCount

      if (field.frameEnd) {
        val wordCount = (frameBits + 63) / 64
        for (index <- 0 until wordCount) {
          val remaining = frameBits - 64 * index
          val validBits = math.min(64, remaining)
          words += Word(
            data = (frameData >> (64 * index)) & WordMask,
            validBits = validBits,
            frameStart = index == 0,
            frameEnd = index == wordCount - 1
          )
        }
        frameData = BigInt(0)
        frameBits = 0
        frameOpen = false
      }
    }

    require(!frameOpen)
    words.result()
  }

  def packRecords(records: Seq[ZfpEmbeddedGolden.Record]): Seq[Word] =
    packFields(records.zipWithIndex.map { case (record, index) =>
      recordField(record, index, lastBlock = index == records.size - 1)
    })
}
