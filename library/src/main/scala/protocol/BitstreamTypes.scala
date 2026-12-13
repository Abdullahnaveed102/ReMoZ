/*
 * ReMoZ | protocol | BitstreamTypes
 *
 * One bounded field whose least-significant bit is earliest in the stream.
 * - Definitions: LsbBitField, LsbBitWord, LsbBitReadRequest.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * One bounded field whose least-significant bit is earliest in the stream.
  *
  * `bitCount` is in 1..maxBits. Unused high data bits must be zero. Frame
  * markers describe the logical field stream; a reservoir may merge several
  * fields into one physical word or split one field across several words.
  */
class LsbBitField(val maxBits: Int) extends Bundle {
  require(maxBits >= 1)

  val data       = UInt(maxBits.W)
  val bitCount   = UInt(log2Ceil(maxBits + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/**
  * One physical LSB-first reservoir word.
  *
  * Non-final words have exactly `wordBits` valid bits. A final partial word
  * carries its exact meaningful count and zeroes every unused high bit. A file
  * boundary may later materialize those zeros as a complete stored word.
  */
class LsbBitWord(val wordBits: Int = 64) extends Bundle {
  require(wordBits >= 1)

  val data       = UInt(wordBits.W)
  val validBits  = UInt(log2Ceil(wordBits + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/**
  * A request to remove bits from an LSB-first reservoir.
  *
  * Normal requests use a count in 1..maxBits. A finish request uses count zero
  * and asks the reader to validate the final marker and zero terminal padding.
  */
class LsbBitReadRequest(val maxBits: Int = 64) extends Bundle {
  require(maxBits >= 1)

  val bitCount   = UInt(log2Ceil(maxBits + 1).W)
  val finishFrame = Bool()
}

/** Response to an LSB-first read request; `frameEnd` acknowledges finish. */
class LsbBitReadResponse(val maxBits: Int = 64) extends Bundle {
  require(maxBits >= 1)

  val data      = UInt(maxBits.W)
  val bitCount  = UInt(log2Ceil(maxBits + 1).W)
  val frameEnd  = Bool()
}
