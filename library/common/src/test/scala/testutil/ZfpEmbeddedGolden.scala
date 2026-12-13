/*
 * ReMoZ | testutil | ZfpEmbeddedGolden
 *
 * Independent scalar model of the four-lane zfp embedded bit-plane code.
 * - Methods: encode, decode.
 */

package modularhwcomp.testutil

/**
  * Independent scalar model of the four-lane zfp embedded bit-plane code.
  *
  * This intentionally follows the reference loops rather than the hardware's
  * transition tables, so randomized comparisons can expose table-generation or
  * bit-order mistakes.
  */
object ZfpEmbeddedGolden {
  final case class Record(precisionCode: Int, payload: BigInt, payloadBitCount: Int)

  val MaxPayloadBits = 131

  def encode(coefficients: Seq[BigInt]): Record = {
    require(coefficients.size == 4)
    val normalized = coefficients.map(ZfpCoefficientGolden.u32)
    val precision = ZfpCoefficientGolden.precision(normalized)
    var payload = BigInt(0)
    var cursor = 0
    var activeCount = 0

    def append(bit: Int): Unit = {
      payload |= BigInt(bit & 1) << cursor
      cursor += 1
    }

    for (plane <- 0 until precision) {
      val coefficientBit = 31 - plane
      var pattern = 0
      for (lane <- 0 until 4) {
        pattern |= (((normalized(lane) >> coefficientBit) & 1).toInt << lane)
      }

      var remaining = pattern >> activeCount
      for (lane <- 0 until activeCount)
        append((pattern >> lane) & 1)

      var continue = activeCount < 4
      while (continue) {
        val anyRemaining = if (remaining != 0) 1 else 0
        append(anyRemaining)
        if (anyRemaining == 0) {
          continue = false
        } else {
          var exposed = false
          while (activeCount < 3 && !exposed) {
            val laneBit = remaining & 1
            append(laneBit)
            if (laneBit != 0)
              exposed = true
            else {
              remaining >>= 1
              activeCount += 1
            }
          }
          remaining >>= 1
          activeCount += 1
          continue = activeCount < 4
        }
      }
    }

    require(cursor >= 1 && cursor <= MaxPayloadBits)
    Record(precision - 1, payload, cursor)
  }

  def decode(record: Record): Either[String, Seq[BigInt]] = {
    if (record.precisionCode < 0 || record.precisionCode > 31)
      return Left("precision code")
    if (record.payloadBitCount < 1 || record.payloadBitCount > MaxPayloadBits)
      return Left("payload count")
    if ((record.payload >> record.payloadBitCount) != 0)
      return Left("high payload")

    val precision = record.precisionCode + 1
    val coefficients = Array.fill(4)(BigInt(0))
    var cursor = 0
    var activeCount = 0

    def read(): Either[String, Int] = {
      if (cursor >= record.payloadBitCount) {
        Left("truncated")
      } else {
        val bit = ((record.payload >> cursor) & 1).toInt
        cursor += 1
        Right(bit)
      }
    }

    for (plane <- 0 until precision) {
      val coefficientBit = 31 - plane
      var pattern = 0

      for (lane <- 0 until activeCount) {
        read() match {
          case Left(error) => return Left(error)
          case Right(bit) => pattern |= bit << lane
        }
      }

      var continue = activeCount < 4
      while (continue) {
        read() match {
          case Left(error) => return Left(error)
          case Right(0) => continue = false
          case Right(_) =>
            var exposed = false
            while (activeCount < 3 && !exposed) {
              read() match {
                case Left(error) => return Left(error)
                case Right(0) => activeCount += 1
                case Right(_) => exposed = true
              }
            }
            pattern |= 1 << activeCount
            activeCount += 1
            continue = activeCount < 4
        }
      }

      for (lane <- 0 until 4) {
        if (((pattern >> lane) & 1) != 0)
          coefficients(lane) |= BigInt(1) << coefficientBit
      }
    }

    if (cursor != record.payloadBitCount)
      Left("payload count mismatch")
    else
      Right(coefficients.toSeq)
  }
}
