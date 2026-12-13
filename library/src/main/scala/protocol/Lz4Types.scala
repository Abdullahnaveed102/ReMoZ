/*
 * ReMoZ | protocol | Lz4Types
 *
 * One semantic LZ4 sequence: literals followed by an optional backward match.
 * - Definitions: Lz4Sequence, Lz4DecodedHeader.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * One semantic LZ4 sequence: literals followed by an optional backward match.
  *
  * The bounded literal payload is a format adapter concern, not a shared-LZ
  * restriction. Adjacent shared literal tokens are coalesced here because a
  * literal-only LZ4 sequence is necessarily the final sequence of a block.
  */
class Lz4Sequence(val maxLiteralBytes: Int) extends Bundle {
  require(maxLiteralBytes >= 1)

  val literalData   = UInt((maxLiteralBytes * 8).W)
  val literalLength = UInt(log2Ceil(maxLiteralBytes + 1).W)
  val hasMatch      = Bool()
  val offset        = UInt(16.W)
  val matchLength   = UInt(32.W)
  val frameStart    = Bool()
  val frameEnd      = Bool()
}

/** Fields recovered from the project-local 24-byte `L4I1` wrapper. */
class Lz4DecodedHeader extends Bundle {
  val elementBits  = UInt(7.W)
  val sourceBytes  = UInt(64.W)
  val payloadBytes = UInt(64.W)
}
