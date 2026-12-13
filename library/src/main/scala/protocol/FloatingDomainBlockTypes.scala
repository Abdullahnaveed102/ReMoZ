/*
 * ReMoZ | protocol | FloatingDomainBlockTypes
 *
 * Published ownership record for one retained floating-domain block.
 * - Definitions: FloatingDomainBlockArtifactDescriptor, FloatingDomainRawReadResponse,
 *   FloatingDomainBlockRelease.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Published ownership record for one retained floating-domain block.
  *
  * The original stored-bit block is always addressable. `compactAvailable`
  * additionally exposes a dense finite-normal stream plus an ordered exact side
  * stream. A capacity miss is therefore a valid raw-only artifact rather than a
  * failed transaction.
  */
final class FloatingDomainBlockArtifactDescriptor(
    val maxBlockSize: Int
) extends Bundle {
  require(maxBlockSize >= 2, "floating-domain block capacity must be at least two")

  val tag = new BlockTag
  val compactAvailable = Bool()
  val bypassCount = UInt(log2Ceil(maxBlockSize + 1).W)
  val selectionStatus = StreamStatus()
}

/** One exact stored-bit value returned by the raw addressed service. */
final class FloatingDomainRawReadResponse(
    val sampleBits: Int,
    val maxBlockSize: Int
) extends Bundle {
  require(sampleBits >= 1, "floating-domain raw sample width must be positive")
  require(maxBlockSize >= 2, "floating-domain raw capacity must be at least two")

  val position = UInt(log2Ceil(maxBlockSize).W)
  val storedBits = UInt(sampleBits.W)
}

/** Full block identity required to release a retained floating-domain artifact. */
final class FloatingDomainBlockRelease extends Bundle {
  val frameId = UInt(16.W)
  val blockIndex = UInt(32.W)
}
