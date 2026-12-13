/*
 * ReMoZ | testutil | SnappyGolden
 *
 * Independent host-side model for the bounded raw Snappy subset in hardware.
 * - Methods: encodeVarint, encodeRecord, encodeRaw.
 */

package modularhwcomp.testutil

import scala.collection.mutable.ArrayBuffer

/** Independent host-side model for the bounded raw Snappy subset in hardware. */
object SnappyGolden {
  sealed trait Record {
    def decodedBytes: Int
  }
  final case class Literal(bytes: Vector[Int]) extends Record {
    require(bytes.nonEmpty)
    override val decodedBytes: Int = bytes.size
  }
  final case class Copy(kind: Int, offset: Long, length: Int) extends Record {
    require(kind >= 1 && kind <= 3)
    require(offset > 0 && offset <= 0xffffffffL)
    require(length >= 1 && length <= 64)
    override val decodedBytes: Int = length
  }

  def encodeVarint(value: Long): Vector[Int] = {
    require(value >= 0 && value <= 0xffffffffL)
    val result = ArrayBuffer.empty[Int]
    var remaining = value
    do {
      val payload = (remaining & 0x7f).toInt
      remaining >>>= 7
      result += (if (remaining == 0) payload else payload | 0x80)
    } while (remaining != 0)
    result.toVector
  }

  private def littleEndian(value: Long, bytes: Int): Vector[Int] =
    Vector.tabulate(bytes)(index => ((value >>> (8 * index)) & 0xff).toInt)

  def encodeRecord(record: Record): Vector[Int] = record match {
    case Literal(bytes) =>
      val encodedLength = bytes.size - 1
      if (bytes.size <= 60) {
        Vector(encodedLength << 2) ++ bytes
      } else {
        val lengthBytes =
          if (encodedLength <= 0xff) 1
          else if (encodedLength <= 0xffff) 2
          else if (encodedLength <= 0xffffff) 3
          else 4
        Vector((59 + lengthBytes) << 2) ++
          littleEndian(encodedLength, lengthBytes) ++ bytes
      }

    case Copy(1, offset, length) =>
      require(offset < 2048 && length >= 4 && length <= 11)
      Vector(
        1 | ((length - 4) << 2) | (((offset >>> 8).toInt & 7) << 5),
        (offset & 0xff).toInt
      )

    case Copy(2, offset, length) =>
      require(offset <= 0xffff)
      Vector(2 | ((length - 1) << 2)) ++ littleEndian(offset, 2)

    case Copy(3, offset, length) =>
      Vector(3 | ((length - 1) << 2)) ++ littleEndian(offset, 4)
  }

  def encodeRaw(records: Seq[Record]): Vector[Int] = {
    val sourceBytes = records.map(_.decodedBytes.toLong).sum
    encodeVarint(sourceBytes) ++ records.flatMap(encodeRecord)
  }

  /** Decodes raw bytes with overlapping-copy behavior for interop checks. */
  def decodeRaw(raw: Seq[Int]): Vector[Int] = {
    require(raw.nonEmpty)
    var index = 0
    var shift = 0
    var sourceBytes = 0L
    var more = true
    var count = 0
    while (more) {
      require(index < raw.size && count < 5)
      val byte = raw(index) & 0xff
      if (count == 4) require((byte & 0x70) == 0)
      sourceBytes |= (byte & 0x7f).toLong << shift
      more = (byte & 0x80) != 0
      index += 1
      shift += 7
      count += 1
    }

    val output = ArrayBuffer.empty[Int]
    while (index < raw.size) {
      val tag = raw(index) & 0xff
      index += 1
      (tag & 3) match {
        case 0 =>
          val code = tag >>> 2
          val length =
            if (code < 60) code + 1
            else {
              val lengthBytes = code - 59
              require(lengthBytes >= 1 && lengthBytes <= 4)
              require(index + lengthBytes <= raw.size)
              var encoded = 0L
              for (byteIndex <- 0 until lengthBytes)
                encoded |= (raw(index + byteIndex) & 0xff).toLong <<
                  (8 * byteIndex)
              index += lengthBytes
              require(encoded < 0xffffffffL)
              (encoded + 1).toInt
            }
          require(index + length <= raw.size)
          output ++= raw.slice(index, index + length).map(_ & 0xff)
          index += length

        case kind =>
          val (length, offsetBytes, highOffset) = kind match {
            case 1 => (((tag >>> 2) & 7) + 4, 1, (tag & 0xe0) << 3)
            case 2 => ((tag >>> 2) + 1, 2, 0)
            case 3 => ((tag >>> 2) + 1, 4, 0)
          }
          require(index + offsetBytes <= raw.size)
          var offset = highOffset.toLong
          for (byteIndex <- 0 until offsetBytes)
            offset |= (raw(index + byteIndex) & 0xff).toLong <<
              (8 * byteIndex)
          index += offsetBytes
          require(offset > 0 && offset <= output.size)
          for (_ <- 0 until length)
            output += output(output.size - offset.toInt)
      }
      require(output.size <= sourceBytes)
    }
    require(output.size == sourceBytes)
    output.toVector
  }
}
