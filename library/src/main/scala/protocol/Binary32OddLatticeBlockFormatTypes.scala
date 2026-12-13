/*
 * ReMoZ | protocol | Binary32OddLatticeBlockFormatTypes
 *
 * Exact byte-accounting result for one frozen BOL1 block record.
 * - Definitions: Binary32OddLatticeBlockCostResult.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Exact byte-accounting result for one frozen BOL1 block record.
  *
  * All byte counts include the selected block-mode/count prefix but exclude the
  * common 20-byte frame header. A raw cost may be available even when the proof
  * candidate is unavailable or malformed; the later selector must still join a
  * matching live raw owner before treating that cost as a usable fallback.
  */
final class Binary32OddLatticeBlockCostResult(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 block-cost capacity must be in [1, 64]"
  )

  val tag = new BlockTag
  val rawCostAvailable = Bool()
  /** Explicit live-owner token, independent from serialized candidacy. */
  val candidateOwnerLive = Bool()
  val candidateCostAvailable = Bool()
  val selectionStatus = StreamStatus()
  // Durable-owner metadata is preserved for every canonical live owner,
  // including the raw-selected all-bypass case, and zero otherwise.
  val scale = SInt(9.W)
  val base = SInt(64.W)
  val step = UInt(64.W)
  val bitWidth = UInt(log2Ceil(65).W)
  val bypassCount = UInt(log2Ceil(maxBlockSize + 1).W)
  val candidateMode = UInt(8.W)
  val numericCount = UInt(log2Ceil(maxBlockSize + 1).W)
  val bitmapByteCount = UInt(64.W)
  val codeBitCount = UInt(64.W)
  val codeByteCount = UInt(64.W)
  val bypassByteCount = UInt(64.W)
  val rawBlockByteCount = UInt(64.W)
  val candidateBlockByteCount = UInt(64.W)
}
