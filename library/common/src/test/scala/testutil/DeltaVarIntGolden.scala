/*
 * ReMoZ | testutil | DeltaVarIntGolden
 *
 * Independent software model for the first composed hardware codec.
 * - Methods: zigZag, uleb128, compress.
 */

package modularhwcomp.testutil

import scala.collection.mutable.ArrayBuffer

/** Independent software model for the first composed hardware codec. */
object DeltaVarIntGolden {
  def zigZag(value: BigInt): BigInt = {
    if (value >= 0) value << 1 else ((-value) << 1) - 1
  }

  def uleb128(value: BigInt): Seq[Int] = {
    require(value >= 0, "ULEB128 accepts only unsigned values")
    val bytes = ArrayBuffer.empty[Int]
    var remaining = value
    do {
      var byte = (remaining & 0x7f).toInt
      remaining = remaining >> 7
      if (remaining != 0) byte |= 0x80
      bytes += byte
    } while (remaining != 0)
    bytes.toSeq
  }

  def compress(samples: Seq[BigInt]): Seq[Int] = {
    samples.indices.flatMap { index =>
      val delta = if (index == 0) samples(index) else samples(index) - samples(index - 1)
      uleb128(zigZag(delta))
    }
  }

  def pack(bytes: Seq[Int], busBytes: Int): Seq[(BigInt, Int, Boolean, Boolean)] = {
    require(busBytes >= 1)
    bytes.grouped(busBytes).toSeq.zipWithIndex.map { case (group, index) =>
      val data = group.zipWithIndex.foldLeft(BigInt(0)) { case (acc, (byte, lane)) =>
        acc | (BigInt(byte & 0xff) << (8 * lane))
      }
      (data, group.size, index == 0, index == (bytes.size - 1) / busBytes)
    }
  }
}
