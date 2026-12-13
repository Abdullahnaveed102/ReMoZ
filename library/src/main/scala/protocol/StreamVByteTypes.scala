/*
 * ReMoZ | protocol | StreamVByteTypes
 *
 * Fixed group geometry used by the StreamVByte control byte.
 * - Definitions: StreamVByteConstants, StreamVByteLayoutConfig, StreamVByteDecodedHeader.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Fixed group geometry used by the StreamVByte control byte. */
object StreamVByteConstants {
  val ValuesPerGroup: Int = 4
  val MaxDataBytesPerGroup: Int = 16
  val HeaderBytes: Int = 16
}

/** Runtime frame extent supplied to a bounded StreamVByte layout module. */
class StreamVByteLayoutConfig extends Bundle {
  val sourceItemCount = UInt(64.W)
}

/** Validated fields recovered from the fixed 16-byte SVBI header. */
class StreamVByteDecodedHeader extends Bundle {
  val elementBits     = UInt(7.W)
  val sourceItemCount = UInt(64.W)
}

/**
  * Four-or-fewer unsigned values annotated with their StreamVByte byte codes.
  *
  * A code is the encoded byte count minus one: zero through three represent
  * one through four little-endian data bytes. Invalid lanes are zeroed, and
  * `dataBytes` is the exact sum for the valid prefix.
  */
class StreamVByteClassifiedGroup(val valueBits: Int) extends Bundle {
  require(Seq(16, 32).contains(valueBits),
    "StreamVByte groups support normalized unsigned 16- or 32-bit values")

  val values     = Vec(StreamVByteConstants.ValuesPerGroup, UInt(valueBits.W))
  val codes      = Vec(StreamVByteConstants.ValuesPerGroup, UInt(2.W))
  val nValues    = UInt(log2Ceil(StreamVByteConstants.ValuesPerGroup + 1).W)
  val dataBytes  = UInt(log2Ceil(StreamVByteConstants.MaxDataBytesPerGroup + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/**
  * Classified group augmented with its packed one-byte StreamVByte key.
  *
  * Values and codes stay attached so the next data emitter can consume one
  * atomic record without reclassifying values or synchronizing a side stream.
  */
class StreamVByteKeyedGroup(val valueBits: Int) extends Bundle {
  require(Seq(16, 32).contains(valueBits))

  val values     = Vec(StreamVByteConstants.ValuesPerGroup, UInt(valueBits.W))
  val codes      = Vec(StreamVByteConstants.ValuesPerGroup, UInt(2.W))
  val key        = UInt(8.W)
  val nValues    = UInt(log2Ceil(StreamVByteConstants.ValuesPerGroup + 1).W)
  val dataBytes  = UInt(log2Ceil(StreamVByteConstants.MaxDataBytesPerGroup + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/**
  * Canonical group before the format-level key/data streams are separated.
  *
  * Payload byte zero occupies bits 7:0. The layout writer sends `key`
  * to the control region and the low `nBytes` payload bytes to the data region.
  */
class StreamVByteEncodedGroup extends Bundle {
  val key        = UInt(8.W)
  val payload    = UInt((StreamVByteConstants.MaxDataBytesPerGroup * 8).W)
  val nBytes     = UInt(log2Ceil(StreamVByteConstants.MaxDataBytesPerGroup + 1).W)
  val nValues    = UInt(log2Ceil(StreamVByteConstants.ValuesPerGroup + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/** Payload bytes for one group, read separately from its control key. */
class StreamVByteDataGroup extends Bundle {
  val payload    = UInt((StreamVByteConstants.MaxDataBytesPerGroup * 8).W)
  val nBytes     = UInt(log2Ceil(StreamVByteConstants.MaxDataBytesPerGroup + 1).W)
  val nValues    = UInt(log2Ceil(StreamVByteConstants.ValuesPerGroup + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/** One control key plus the externally known valid count for its group. */
class StreamVByteKeyGroup extends Bundle {
  val key        = UInt(8.W)
  val nValues    = UInt(log2Ceil(StreamVByteConstants.ValuesPerGroup + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/** Validated per-lane codes recovered from a StreamVByte key. */
class StreamVByteDecodedControl extends Bundle {
  val codes      = Vec(StreamVByteConstants.ValuesPerGroup, UInt(2.W))
  val nValues    = UInt(log2Ceil(StreamVByteConstants.ValuesPerGroup + 1).W)
  val dataBytes  = UInt(log2Ceil(StreamVByteConstants.MaxDataBytesPerGroup + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}
