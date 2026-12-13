/*
 * ReMoZ | protocol | Binary32OddLatticeBlockSelectionTypes
 *
 * Durable outcome of joining one raw BOL1 owner with one candidate-cost ownership token.
 * - Definitions: Binary32OddLatticeBlockSelectionResult.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Durable outcome of joining one raw BOL1 owner with one candidate-cost
  * ownership token.
  *
  * Raw and candidate tags remain separate on terminal mismatches so the parent
  * retains both exact release identities. The selector never reads or releases
  * either owner. Serialize availability alone authorizes use of selected format
  * fields; both owner-live flags remain authoritative on every outcome.
  */
final class Binary32OddLatticeBlockSelectionResult(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 block-selection capacity must be in [1, 64]"
  )

  val rawTag = new BlockTag
  val candidateTag = new BlockTag
  val rawOwnerLive = Bool()
  val candidateOwnerLive = Bool()

  val serializeAvailable = Bool()
  val selectionStatus = StreamStatus()
  val candidateStatus = StreamStatus()
  val selectedMode = UInt(8.W)

  val scale = SInt(9.W)
  val base = SInt(64.W)
  val step = UInt(64.W)
  val bitWidth = UInt(log2Ceil(65).W)
  val bypassCount = UInt(log2Ceil(maxBlockSize + 1).W)
  val numericCount = UInt(log2Ceil(maxBlockSize + 1).W)

  val bitmapByteCount = UInt(64.W)
  val codeBitCount = UInt(64.W)
  val codeByteCount = UInt(64.W)
  val bypassByteCount = UInt(64.W)
  val rawBlockByteCount = UInt(64.W)
  val candidateBlockByteCount = UInt(64.W)
  val selectedBlockByteCount = UInt(64.W)
}
