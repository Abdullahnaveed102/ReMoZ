/*
 * ReMoZ | protocol | CcsdsBasicSequenceTypes
 *
 * Width and capacity rules for one concatenated CCSDS Basic block sequence.
 * - Methods: requireParameters, blockCountBits, bitCountBits.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Width and capacity rules for one concatenated CCSDS Basic block sequence. */
object CcsdsBasicSequenceWidths {
  def requireParameters(
      maxBlocks: Int,
      maxBits: Int,
      frameIdBits: Int
  ): Unit = {
    require(maxBlocks >= 1 && maxBlocks <= 65536,
      "CCSDS sequence maxBlocks must be in [1, 65536]")
    require(maxBits >= 1 && maxBits <= Int.MaxValue - 7,
      "CCSDS sequence maxBits must be positive and safely byte-roundable")
    require(frameIdBits == 16,
      "BlockTag-backed CCSDS sequences currently require frameIdBits=16")
  }

  def blockCountBits(maxBlocks: Int): Int =
    math.max(1, log2Ceil(maxBlocks + 1))

  def bitCountBits(maxBits: Int): Int =
    math.max(1, log2Ceil(maxBits + 1))

  def byteCountBits(maxBits: Int): Int =
    math.max(1, log2Ceil(((maxBits + 7) / 8) + 1))
}

/** Starts a forward sequence whose exact bit count is learned at frame end. */
final class CcsdsBasicSequenceFormatConfig(
    val maxBlocks: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  CcsdsBasicSequenceWidths.requireParameters(maxBlocks, 1, frameIdBits)

  val frameId = UInt(frameIdBits.W)
  val blockCount = UInt(CcsdsBasicSequenceWidths.blockCountBits(maxBlocks).W)
}

/** Starts an inverse sequence with only its physical byte extent. */
final class CcsdsBasicSequenceParseConfig(
    val maxBlocks: Int,
    val maxBits: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  CcsdsBasicSequenceWidths.requireParameters(maxBlocks, maxBits, frameIdBits)

  val frameId = UInt(frameIdBits.W)
  val blockCount = UInt(CcsdsBasicSequenceWidths.blockCountBits(maxBlocks).W)
  val byteCount = UInt(CcsdsBasicSequenceWidths.byteCountBits(maxBits).W)
}

/** Exact logical and physical extent of a validated Basic block sequence. */
final class CcsdsBasicSequenceInfo(
    val maxBlocks: Int,
    val maxBits: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  CcsdsBasicSequenceWidths.requireParameters(maxBlocks, maxBits, frameIdBits)

  val frameId = UInt(frameIdBits.W)
  val blockCount = UInt(CcsdsBasicSequenceWidths.blockCountBits(maxBlocks).W)
  val bitCount = UInt(CcsdsBasicSequenceWidths.bitCountBits(maxBits).W)
  val byteCount = UInt(CcsdsBasicSequenceWidths.byteCountBits(maxBits).W)
}
