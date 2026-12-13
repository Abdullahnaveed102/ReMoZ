/*
 * ReMoZ | protocol | RiceFieldTypes
 *
 * Shared elaboration and counter rules for bounded Rice field codecs.
 * - Methods: requireParameters, countBits, kBits.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Shared elaboration and counter rules for bounded Rice field codecs. */
object RiceFieldWidths {
  def requireParameters(
      sampleBits: Int,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int
  ): Unit = {
    require(sampleBits >= 2 && sampleBits <= 32,
      "Rice field codecs support code widths 2 through 32")
    require(maxCodes >= 1 && maxCodes <= 4096,
      "Rice field-code capacity must be in [1, 4096]")
    require(maxK >= 0 && maxK < sampleBits,
      "Rice maximum k must be in [0, sampleBits)")
    require(frameIdBits >= 1 && frameIdBits <= 32,
      "Rice frame identifier width must be in [1, 32]")
  }

  def countBits(maxCodes: Int): Int = math.max(1, log2Ceil(maxCodes + 1))

  def kBits(maxK: Int): Int = math.max(1, log2Ceil(maxK + 1))

  /** Worst case: every quotient is 2^sampleBits-1 and needs its terminator. */
  def unaryBitCountBits(sampleBits: Int, maxCodes: Int): Int =
    math.max(1, (BigInt(maxCodes) << sampleBits).bitLength)

  def remainderBitCountBits(maxCodes: Int, maxK: Int): Int =
    math.max(1, (BigInt(maxCodes) * BigInt(maxK)).bitLength)
}

/** Commands one canonical quotient or remainder frame. */
final class RiceFieldFrameConfig(
    val sampleBits: Int,
    val maxCodes: Int,
    val maxK: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  RiceFieldWidths.requireParameters(sampleBits, maxCodes, maxK, frameIdBits)

  val frameId = UInt(frameIdBits.W)
  val codeCount = UInt(RiceFieldWidths.countBits(maxCodes).W)
  val k = UInt(RiceFieldWidths.kBits(maxK).W)
}

/** Exact size metadata for one emitted unary-quotient frame. */
final class RiceUnaryFrameInfo(
    val sampleBits: Int,
    val maxCodes: Int,
    val maxK: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  RiceFieldWidths.requireParameters(sampleBits, maxCodes, maxK, frameIdBits)

  val frameId = UInt(frameIdBits.W)
  val codeCount = UInt(RiceFieldWidths.countBits(maxCodes).W)
  val k = UInt(RiceFieldWidths.kBits(maxK).W)
  val bitCount = UInt(
    RiceFieldWidths.unaryBitCountBits(sampleBits, maxCodes).W)
}

/** Exact size metadata for one emitted fixed-k remainder frame. */
final class RiceRemainderFrameInfo(
    val sampleBits: Int,
    val maxCodes: Int,
    val maxK: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  RiceFieldWidths.requireParameters(sampleBits, maxCodes, maxK, frameIdBits)

  val frameId = UInt(frameIdBits.W)
  val codeCount = UInt(RiceFieldWidths.countBits(maxCodes).W)
  val k = UInt(RiceFieldWidths.kBits(maxK).W)
  val bitCount = UInt(
    RiceFieldWidths.remainderBitCountBits(maxCodes, maxK).W)
}
