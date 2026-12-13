/*
 * ReMoZ | protocol | ZeroBitmapTypes
 *
 * Neutral result of stable zero compaction over one bounded sample block.
 * - Definitions: ZeroCompactedBlock.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Neutral result of stable zero compaction over one bounded sample block.
  *
  * `bitmap(i)` records whether source position `i` was nonzero, while the
  * active prefix of `values` contains those nonzero samples in source order.
  * Unlike [[SparseMapBlock]], this record makes no raw-versus-sparse format
  * decision, so codecs can apply their own byte-cost or fidelity policy.
  */
class ZeroCompactedBlock(val maxBlockSize: Int, val sampleBits: Int)
    extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(sampleBits >= 1)

  val tag = new BlockTag
  val bitmap = UInt(maxBlockSize.W)
  val valueCount = UInt(log2Ceil(maxBlockSize + 1).W)
  val values = Vec(maxBlockSize, UInt(sampleBits.W))
}
