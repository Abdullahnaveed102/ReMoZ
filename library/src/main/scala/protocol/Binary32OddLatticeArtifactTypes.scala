/*
 * ReMoZ | protocol | Binary32OddLatticeArtifactTypes
 *
 * Scalar ownership record for one retained binary32 odd-lattice candidate.
 * - Definitions: Binary32OddLatticeCandidateArtifactDescriptor,
 *   Binary32OddLatticeCandidateReadRequest, Binary32OddLatticeCandidateReadResponse.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Scalar ownership record for one retained binary32 odd-lattice candidate. */
final class Binary32OddLatticeCandidateArtifactDescriptor(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 4096,
    "binary32 odd-lattice candidate capacity must be in [1, 4096]"
  )

  val tag = new BlockTag
  val candidateAvailable = Bool()
  val selectionStatus = StreamStatus()
  val scale = SInt(9.W)
  val base = SInt(64.W)
  val step = UInt(64.W)
  val bitWidth = UInt(log2Ceil(65).W)
  val bypassCount = UInt(log2Ceil(maxBlockSize + 1).W)
}

/** Fully tagged addressed request for one retained candidate position. */
final class Binary32OddLatticeCandidateReadRequest(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 4096,
    "binary32 odd-lattice candidate capacity must be in [1, 4096]"
  )

  val tag = new BlockTag
  val position = UInt(math.max(1, log2Ceil(maxBlockSize)).W)
}

/** Fully tagged response for one retained format-neutral candidate position. */
final class Binary32OddLatticeCandidateReadResponse(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 4096,
    "binary32 odd-lattice candidate capacity must be in [1, 4096]"
  )

  val tag = new BlockTag
  val position = UInt(math.max(1, log2Ceil(maxBlockSize)).W)
  val code = UInt(64.W)
  val bypassBits = UInt(32.W)
  val bypass = Bool()
}

/** Exact full-tag release for a retained odd-lattice candidate artifact. */
final class Binary32OddLatticeCandidateRelease extends Bundle {
  val tag = new BlockTag
}
