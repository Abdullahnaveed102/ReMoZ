/*
 * ReMoZ | protocol | Binary32BlockScaledTypes
 *
 * Physical widths for the exact checked binary32 block-scaling boundary.
 * - Definitions: Binary32BlockScaledConstants, Binary32BlockScaleDecision,
 *   Binary32ScaledInt64Beat.
 */

package modularhwcomp.protocol

import chisel3._

/** Physical widths for the exact checked binary32 block-scaling boundary. */
object Binary32BlockScaledConstants {
  val ScaledValueBits = 64
  val ScaleBits = Binary32DyadicConstants.ExponentBits
}

/**
  * One backpressured, block-ordered decision produced by a checked transform.
  *
  * `candidateAvailable` is true exactly when the corresponding transformed
  * scalar stream exists.  The complete block tag is retained on every outcome
  * so a parent can select the matching independently stored raw artifact.  On
  * success, `tag.itemCount` and `scale` describe the candidate stream.  On
  * failure, only the candidate-only scale is canonical zero; this record never
  * carries or claims ownership of raw data.
  */
final class Binary32BlockScaleDecision(val maxBlockSize: Int) extends Bundle {
  require(
    maxBlockSize >= 1,
    "binary32 block-scale decision capacity must be positive"
  )

  val tag = new BlockTag
  val candidateAvailable = Bool()
  val selectionStatus = StreamStatus()
  val scale = SInt(Binary32BlockScaledConstants.ScaleBits.W)
}

/**
  * Scalar-stream exact signed-64 image of one binary32 dyadic block.
  *
  * A clear `bypass` bit selects `scaledValue * 2^scale`, where the scale lives
  * in the preceding block decision.  A set bypass bit selects the original
  * non-finite-normal binary32 stored pattern in `bypassBits`; its scaled value
  * is canonical zero.  Numeric lanes have canonical-zero bypass bits.
  */
final class Binary32ScaledInt64Beat extends Bundle {
  val scaledValue = SInt(Binary32BlockScaledConstants.ScaledValueBits.W)
  val bypassBits = UInt(Binary32DyadicConstants.StoredBits.W)
  val bypass = Bool()
  val nSamples = UInt(1.W)
  val frameStart = Bool()
  val frameEnd = Bool()
}
