/*
 * ReMoZ | protocol | LzTypes
 *
 * Format-neutral shared-LZ token kind.
 * - Definitions: LzTokenKind, LzToken, LzCandidateConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Format-neutral shared-LZ token kind. */
object LzTokenKind extends ChiselEnum {
  val Literal, Match = Value
}

/**
  * A bounded record shared by the LZ4 and Snappy replay paths.
  *
  * Literal bytes occupy contiguous little-endian lanes in `literalData`. A match
  * carries only a backward offset and reconstructed length. The unused half of
  * either variant must be canonical zero so malformed streams cannot hide data.
  */
class LzToken(val maxLiteralBytes: Int) extends Bundle {
  require(maxLiteralBytes >= 1)

  val kind          = LzTokenKind()
  val literalData   = UInt((maxLiteralBytes * 8).W)
  val literalLength = UInt(log2Ceil(maxLiteralBytes + 1).W)
  val offset        = UInt(32.W)
  val matchLength   = UInt(32.W)
  val frameStart    = Bool()
  val frameEnd      = Bool()
}

/** Runtime limits for the shared four-byte candidate table. */
class LzCandidateConfig extends Bundle {
  val frameId   = UInt(16.W)
  val maxOffset = UInt(32.W)
}

/** One four-byte source window presented to the hash/candidate stage. */
class LzWindow extends Bundle {
  val word       = UInt(32.W)
  val position   = UInt(32.W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/** Prior hash-table entry and exact four-byte validation result. */
class LzMatchCandidate extends Bundle {
  val frameId           = UInt(16.W)
  val word              = UInt(32.W)
  val position          = UInt(32.W)
  val candidatePosition = UInt(32.W)
  val offset            = UInt(32.W)
  val matched           = Bool()
  val frameStart        = Bool()
  val frameEnd          = Bool()
}

/** One byte comparison supplied by an external source/history read scheduler. */
class LzCompareBeat extends Bundle {
  val currentByte    = UInt(8.W)
  val candidateByte  = UInt(8.W)
  val position       = UInt(32.W)
  val offset         = UInt(32.W)
  val first          = Bool()
  val lastComparison = Bool()
}

/** Greedy length decision for one validated candidate. */
class LzMatchDecision extends Bundle {
  val position = UInt(32.W)
  val offset   = UInt(32.W)
  val length   = UInt(32.W)
  val matched  = Bool()
}

/**
  * Runtime policy for the bounded shared-LZ forward path.
  *
  * A position is searched only when at least searchLookaheadBytes remain.
  * Match extension stops before reservedTailBytes, which permits LZ4-style
  * final-literal policies while allowing Snappy to configure a zero-byte tail.
  */
class LzGreedyConfig extends Bundle {
  val frameId              = UInt(16.W)
  val sourceBytes          = UInt(32.W)
  val maxOffset            = UInt(32.W)
  val searchLookaheadBytes = UInt(8.W)
  val reservedTailBytes    = UInt(8.W)
}

/** One candidate-extension request against immutable buffered source bytes. */
class LzMatchProbe extends Bundle {
  val position            = UInt(32.W)
  val candidatePosition   = UInt(32.W)
  val offset              = UInt(32.W)
  val compareEndExclusive = UInt(32.W)
}

/**
  * Match decision consumed by the literal/match sequence scheduler.
  *
  * A terminal no-match record has lastDecision set with zero offset/length and
  * position equal to the source length.
  */
class LzSequenceDecision extends Bundle {
  val position     = UInt(32.W)
  val offset       = UInt(32.W)
  val length       = UInt(32.W)
  val matched      = Bool()
  val lastDecision = Bool()
}

/** Completion summary from the rolling source-window stage. */
class LzWindowSummary extends Bundle {
  val frameId     = UInt(16.W)
  val sourceBytes = UInt(32.W)
  val windowCount = UInt(32.W)
}

/** Completion summary from the semantic token sequence scheduler. */
class LzTokenSummary extends Bundle {
  val frameId    = UInt(16.W)
  val tokenCount = UInt(32.W)
}
