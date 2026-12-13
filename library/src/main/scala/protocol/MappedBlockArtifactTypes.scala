/*
 * ReMoZ | protocol | MappedBlockArtifactTypes
 *
 * Width rules shared by a reference-plus-mapped-residual artifact owner.
 * - Methods: requireParameters, addressBits, countBits.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Width rules shared by a reference-plus-mapped-residual artifact owner. */
object MappedBlockArtifactWidths {
  def requireParameters(sampleBits: Int, maxCodes: Int): Unit = {
    require(sampleBits >= 2 && sampleBits <= 32,
      "mapped block artifact code width must be in [2, 32]")
    require(maxCodes >= 1 && maxCodes <= 4095,
      "mapped block artifact residual capacity must be in [1, 4095]")
  }

  def addressBits(maxCodes: Int): Int = math.max(1, log2Ceil(maxCodes))
  def countBits(maxCodes: Int): Int = math.max(1, log2Ceil(maxCodes + 1))
}

/** Atomic ownership outcome for one reference-plus-residual coding block. */
final class MappedBlockArtifactDescriptor(
    val sampleBits: Int,
    val maxCodes: Int
) extends Bundle {
  MappedBlockArtifactWidths.requireParameters(sampleBits, maxCodes)

  val tag = new BlockTag
  val reference = UInt(sampleBits.W)
  val mappedCount = UInt(MappedBlockArtifactWidths.countBits(maxCodes).W)
  val artifactAvailable = Bool()
  val selectionStatus = StreamStatus()
}

/** Fully tagged addressed request for one retained mapped residual. */
final class MappedBlockArtifactReadRequest(val maxCodes: Int) extends Bundle {
  require(maxCodes >= 1 && maxCodes <= 4095)

  val tag = new BlockTag
  val position = UInt(MappedBlockArtifactWidths.addressBits(maxCodes).W)
}

/** Exact mapped-residual response for one fully tagged request. */
final class MappedBlockArtifactReadResponse(
    val sampleBits: Int,
    val maxCodes: Int
) extends Bundle {
  MappedBlockArtifactWidths.requireParameters(sampleBits, maxCodes)

  val tag = new BlockTag
  val position = UInt(MappedBlockArtifactWidths.addressBits(maxCodes).W)
  val mappedValue = UInt(sampleBits.W)
}

/** Exact full-tag release for a retained mapped block artifact. */
final class MappedBlockArtifactRelease extends Bundle {
  val tag = new BlockTag
}

/** Completion of one scheduler replay, before physical-store release. */
final class RiceMappedBlockReplayCompletion(val frameIdBits: Int = 16)
    extends Bundle {
  require(frameIdBits == 16,
    "BlockTag-backed Rice replay currently requires a 16-bit frame identity")

  val frameId = UInt(frameIdBits.W)
  val blockIndex = UInt(32.W)
  val raw = Bool()
  val k = UInt(5.W)
}
