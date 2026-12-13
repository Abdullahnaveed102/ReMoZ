/*
 * ReMoZ | testutil | BlockForBitpackGolden
 *
 * Independent byte model for the exact UInt16 BFP1 comparison format.
 * - Methods: compress, isRaw.
 */

package modularhwcomp.testutil

import scala.collection.mutable.ArrayBuffer

/** Independent byte model for the exact UInt16 BFP1 comparison format. */
object BlockForBitpackGolden {
  private val HeaderBytes = 28
  private val RawFlag = 1

  private def le(value: BigInt, bytes: Int): Vector[Int] =
    Vector.tabulate(bytes)(index =>
      ((value >> (8 * index)) & 0xff).toInt)

  private def appendLe(
      out: ArrayBuffer[Int],
      value: BigInt,
      bytes: Int
  ): Unit = out ++= le(value, bytes)

  private def header(
      raw: Boolean,
      sampleBits: Int,
      blockSize: Int,
      sampleCount: Int,
      blockCount: Int,
      entropyBits: Int,
      payloadBytes: Int
  ): Vector[Int] = {
    val out = ArrayBuffer.empty[Int]
    out ++= "BFP1".getBytes("US-ASCII").iterator.map(_ & 0xff)
    out += (if (raw) RawFlag else 0)
    out += sampleBits / 8
    out += blockSize
    out += 0
    appendLe(out, sampleCount, 4)
    appendLe(out, blockCount, 2)
    appendLe(out, 0, 2)
    appendLe(out, 0, 2)
    appendLe(out, 0, 2)
    appendLe(out, entropyBits, 4)
    appendLe(out, payloadBytes, 4)
    require(out.size == HeaderBytes)
    out.toVector
  }

  private def packBlock(
      offsets: Seq[BigInt],
      width: Int
  ): Vector[Int] = {
    val out = ArrayBuffer.empty[Int]
    var accumulator = 0
    var bitIndex = 0
    offsets.foreach { value =>
      for (bit <- 0 until width) {
        accumulator |= (((value >> bit) & 1).toInt << bitIndex)
        bitIndex += 1
        if (bitIndex == 8) {
          out += accumulator
          accumulator = 0
          bitIndex = 0
        }
      }
    }
    if (bitIndex != 0) out += accumulator
    out.toVector
  }

  def compress(
      samples: Seq[BigInt],
      sampleBits: Int = 16,
      blockSize: Int = 64
  ): Vector[Int] = {
    require(Seq(8, 16, 32).contains(sampleBits))
    require(blockSize > 0 && blockSize <= 255)
    val mask = (BigInt(1) << sampleBits) - 1
    require(samples.forall(value => value >= 0 && value <= mask))
    val sampleBytes = sampleBits / 8
    val rawPayload = samples.toVector.flatMap(le(_, sampleBytes))
    val candidatePayload = ArrayBuffer.empty[Int]
    var entropyBits = 0

    samples.grouped(blockSize).foreach { block =>
      val base = block.min
      val offsets = block.map(_ - base)
      val width = offsets.foldLeft(0)((maximum, value) =>
        math.max(maximum, value.bitLength))
      appendLe(candidatePayload, base, sampleBytes)
      candidatePayload += width
      candidatePayload ++= packBlock(offsets, width)
      entropyBits += block.size * width
    }

    val blockCount =
      if (samples.isEmpty) 0 else (samples.size + blockSize - 1) / blockSize
    if (samples.nonEmpty && candidatePayload.size < rawPayload.size) {
      header(
        raw = false,
        sampleBits,
        blockSize,
        samples.size,
        blockCount,
        entropyBits,
        candidatePayload.size
      ) ++ candidatePayload
    } else {
      header(
        raw = true,
        sampleBits,
        blockSize,
        samples.size,
        0,
        0,
        rawPayload.size
      ) ++ rawPayload
    }
  }

  def isRaw(stream: Seq[Int]): Boolean = {
    require(stream.size >= HeaderBytes)
    (stream(4) & RawFlag) != 0
  }
}

