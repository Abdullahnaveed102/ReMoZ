/*
 * ReMoZ | testutil | SzpSimpleIntGolden
 *
 * Independent exact-rational model of the project-local SZp integer stream.
 * - Methods: quantize, reconstruct, packSigns.
 */

package modularhwcomp.testutil

import scala.collection.mutable.ArrayBuffer

/** Independent exact-rational model of the project-local SZp integer stream. */
object SzpSimpleIntGolden {
  final case class Config(elementBits: Int, blockSize: Int, errNumer: BigInt, errDenom: BigInt) {
    require(Seq(16, 32).contains(elementBits))
    require(blockSize >= 1 && blockSize <= 255)
    require(errNumer > 0 && errNumer < (BigInt(1) << 32))
    require(errDenom > 0 && errDenom < (BigInt(1) << 32))
  }

  final case class PackedMagnitude(bytes: Seq[Int], bitWidth: Int)

  def quantize(value: BigInt, cfg: Config): BigInt = {
    val q = value * cfg.errDenom / cfg.errNumer
    require(q >= 0 && q <= Int.MaxValue, s"quantized value $q does not fit positive int32")
    q
  }

  def reconstruct(q: BigInt, cfg: Config): BigInt = q * cfg.errNumer / cfg.errDenom

  def packSigns(signs: Seq[Boolean]): Seq[Int] =
    signs.grouped(8).map { group =>
      group.zipWithIndex.foldLeft(0) { case (byte, (sign, index)) =>
        if (sign) byte | (1 << (7 - index)) else byte
      }
    }.toSeq

  def unpackSigns(bytes: Seq[Int], count: Int): Seq[Boolean] =
    (0 until count).map(index => ((bytes(index / 8) >> (7 - index % 8)) & 1) != 0)

  def packMagnitudes(magnitudes: Seq[BigInt], bitWidth: Int): Seq[Int] = {
    require(bitWidth >= 0 && bitWidth <= 32)
    if (bitWidth == 0) return Seq.empty
    val fullBytes = bitWidth / 8
    val remainder = bitWidth % 8
    val out = ArrayBuffer.empty[Int]

    magnitudes.foreach { magnitude =>
      require(magnitude >= 0 && magnitude.bitLength <= bitWidth)
      val upper = magnitude >> remainder
      (0 until fullBytes).foreach(byte => out += ((upper >> (8 * byte)) & 0xff).toInt)
    }

    if (remainder > 0) {
      var current = 0
      var used = 0
      magnitudes.foreach { magnitude =>
        (remainder - 1 to 0 by -1).foreach { bit =>
          current |= (((magnitude >> bit) & 1).toInt << (7 - used))
          used += 1
          if (used == 8) {
            out += current
            current = 0
            used = 0
          }
        }
      }
      if (used != 0) out += current
    }
    out.toSeq
  }

  def unpackMagnitudes(bytes: Seq[Int], count: Int, bitWidth: Int): Seq[BigInt] = {
    require(bitWidth >= 0 && bitWidth <= 32)
    if (bitWidth == 0) return Seq.fill(count)(BigInt(0))
    val fullBytes = bitWidth / 8
    val remainder = bitWidth % 8
    val upperBytes = count * fullBytes

    (0 until count).map { index =>
      var magnitude = BigInt(0)
      (0 until fullBytes).foreach { byte =>
        magnitude |= BigInt(bytes(index * fullBytes + byte)) << (remainder + 8 * byte)
      }
      (0 until remainder).foreach { bitIndex =>
        val sequence = index * remainder + bitIndex
        val bit = (bytes(upperBytes + sequence / 8) >> (7 - sequence % 8)) & 1
        magnitude |= BigInt(bit) << (remainder - 1 - bitIndex)
      }
      magnitude
    }
  }

  def bytesToBigInt(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) { case (value, (byte, index)) =>
      value | (BigInt(byte & 0xff) << (8 * index))
    }

  def u32le(value: BigInt): Seq[Int] = (0 until 4).map(i => ((value >> (8 * i)) & 0xff).toInt)

  def compress(values: Seq[BigInt], cfg: Config): Seq[Int] = {
    require(values.nonEmpty, "the local SZp format requires q0")
    val maxValue = (BigInt(1) << cfg.elementBits) - 1
    require(values.forall(value => value >= 0 && value <= maxValue))
    val quantized = values.map(quantize(_, cfg))
    val out = ArrayBuffer[Int](cfg.elementBits, cfg.blockSize)
    out ++= u32le(cfg.errNumer)
    out ++= u32le(cfg.errDenom)
    out ++= u32le(quantized.head)

    var previous = quantized.head
    quantized.tail.grouped(cfg.blockSize).foreach { block =>
      val deltas = block.map { current =>
        val delta = current - previous
        previous = current
        delta
      }
      val signs = deltas.map(_ < 0)
      val magnitudes = deltas.map(_.abs)
      val width = magnitudes.foldLeft(0)((max, value) => math.max(max, value.bitLength))
      out += width
      if (width > 0) {
        out ++= packSigns(signs)
        out ++= packMagnitudes(magnitudes, width)
      }
    }
    out.toSeq
  }
}
