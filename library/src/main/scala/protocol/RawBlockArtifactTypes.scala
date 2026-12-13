/*
 * ReMoZ | protocol | RawBlockArtifactTypes
 *
 * Atomic ownership outcome for one configured exact raw block.
 * - Definitions: RawBlockArtifactDescriptor, RawBlockArtifactReadRequest,
 *   RawBlockArtifactReadResponse.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Atomic ownership outcome for one configured exact raw block.
  *
  * Every accepted configuration produces one descriptor.  A successful
  * descriptor owns an addressed artifact until an exact full-tag release;
  * an unavailable descriptor is terminal and owns no readable state.
  */
final class RawBlockArtifactDescriptor(val maxBlockSize: Int) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 4096,
    "raw block artifact capacity must be in [1, 4096]"
  )

  val tag = new BlockTag
  val artifactAvailable = Bool()
  val selectionStatus = StreamStatus()
}

/** Fully tagged addressed request for one retained raw source position. */
final class RawBlockArtifactReadRequest(val maxBlockSize: Int) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 4096,
    "raw block artifact capacity must be in [1, 4096]"
  )

  val tag = new BlockTag
  val position = UInt(math.max(1, log2Ceil(maxBlockSize)).W)
}

/** Exact stored-pattern response for one fully tagged raw request. */
final class RawBlockArtifactReadResponse(
    val sampleBits: Int,
    val maxBlockSize: Int
) extends Bundle {
  require(sampleBits >= 1, "raw block artifact sample width must be positive")
  require(
    maxBlockSize >= 1 && maxBlockSize <= 4096,
    "raw block artifact capacity must be in [1, 4096]"
  )

  val tag = new BlockTag
  val position = UInt(math.max(1, log2Ceil(maxBlockSize)).W)
  val storedBits = UInt(sampleBits.W)
}

/** Exact full-tag release for a retained raw block artifact. */
final class RawBlockArtifactRelease extends Bundle {
  val tag = new BlockTag
}
