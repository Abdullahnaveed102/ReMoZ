/*
 * ReMoZ | protocol | CcsdsBasicBlockTypes
 *
 * Elaboration and count-width rules for the constrained Basic option block.
 * - Methods: requireParameters, countBits, validBitCountBits.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Elaboration and count-width rules for the constrained Basic option block. */
object CcsdsBasicBlockWidths {
  def requireParameters(
      sampleBits: Int,
      maxCodes: Int,
      maxK: Int,
      frameIdBits: Int
  ): Unit = {
    RiceFieldWidths.requireParameters(sampleBits, maxCodes, maxK, frameIdBits)
    require(maxK <= 13,
      "the four-bit constrained Basic option supports split k only through 13")
  }

  def countBits(maxCodes: Int): Int =
    math.max(1, log2Ceil(maxCodes + 1))

  def validBitCountBits(
      sampleBits: Int,
      maxCodes: Int,
      maxK: Int
  ): Int = {
    val headerBits = BigInt(4 + sampleBits)
    val splitBits =
      (BigInt(maxCodes) << sampleBits) + BigInt(maxCodes) * maxK
    val rawBits = BigInt(maxCodes) * sampleBits
    math.max(1, (headerBits + splitBits.max(rawBits)).bitLength)
  }
}

/** Commands one constrained CCSDS 121 Basic block for serialization. */
final class CcsdsBasicBlockFormatConfig(
    val sampleBits: Int,
    val maxCodes: Int,
    val maxK: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  CcsdsBasicBlockWidths.requireParameters(
    sampleBits, maxCodes, maxK, frameIdBits)

  val frameId = UInt(frameIdBits.W)
  val codeCount = UInt(CcsdsBasicBlockWidths.countBits(maxCodes).W)
  val raw = Bool()
  val k = UInt(RiceFieldWidths.kBits(maxK).W)
  val reference = UInt(sampleBits.W)
}

/** Supplies externally known block identity and residual count to the parser. */
final class CcsdsBasicBlockParseConfig(
    val maxCodes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxCodes >= 1 && maxCodes <= 4096)
  require(frameIdBits >= 1 && frameIdBits <= 32)

  val frameId = UInt(frameIdBits.W)
  val codeCount = UInt(CcsdsBasicBlockWidths.countBits(maxCodes).W)
}

/** Parsed option and uncoded reference, published before any payload field. */
final class CcsdsBasicBlockHeader(
    val sampleBits: Int,
    val maxCodes: Int,
    val maxK: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  CcsdsBasicBlockWidths.requireParameters(
    sampleBits, maxCodes, maxK, frameIdBits)

  val frameId = UInt(frameIdBits.W)
  val codeCount = UInt(CcsdsBasicBlockWidths.countBits(maxCodes).W)
  val raw = Bool()
  val k = UInt(RiceFieldWidths.kBits(maxK).W)
  val reference = UInt(sampleBits.W)
}

/** Exact bit extent of one serialized constrained Basic block. */
final class CcsdsBasicBlockInfo(
    val sampleBits: Int,
    val maxCodes: Int,
    val maxK: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  CcsdsBasicBlockWidths.requireParameters(
    sampleBits, maxCodes, maxK, frameIdBits)

  val frameId = UInt(frameIdBits.W)
  val codeCount = UInt(CcsdsBasicBlockWidths.countBits(maxCodes).W)
  val raw = Bool()
  val k = UInt(RiceFieldWidths.kBits(maxK).W)
  val validBits = UInt(
    CcsdsBasicBlockWidths.validBitCountBits(
      sampleBits, maxCodes, maxK).W)
}
