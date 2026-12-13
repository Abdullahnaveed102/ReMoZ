/*
 * ReMoZ | protocol | SnappyTypes
 *
 * Semantic record kinds in a standard Snappy raw stream.
 * - Definitions: SnappyRecordKind, SnappyRecord, SnappyRawHeader.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Semantic record kinds in a standard Snappy raw stream. */
object SnappyRecordKind extends ChiselEnum {
  val Literal, Copy1, Copy2, Copy4 = Value
}

/**
  * One decoded Snappy literal or copy record.
  *
  * Literal bytes occupy contiguous little-endian lanes. Copy records carry the
  * already-decoded backward offset and chunk length; their kind preserves the
  * physical tag form for exact serializer/parser testing.
  */
class SnappyRecord(val maxLiteralBytes: Int) extends Bundle {
  require(maxLiteralBytes >= 1)

  val kind          = SnappyRecordKind()
  val literalData   = UInt((maxLiteralBytes * 8).W)
  val literalLength = UInt(log2Ceil(maxLiteralBytes + 1).W)
  val offset        = UInt(32.W)
  val copyLength    = UInt(7.W)
  val frameStart    = Bool()
  val frameEnd      = Bool()
}

/** Uncompressed byte count recovered from the raw-stream varint preamble. */
class SnappyRawHeader extends Bundle {
  val sourceBytes = UInt(32.W)
}

/** Terminal accounting from the raw Snappy parser. */
class SnappyRawSummary extends Bundle {
  val sourceBytes = UInt(32.W)
  val recordCount = UInt(32.W)
}
