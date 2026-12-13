/*
 * ReMoZ | protocol | Binary32OddLatticeBlockParsingTypes
 *
 * Starts strict parsing of one independently tagged BOL1 block payload.
 * - Definitions: Binary32OddLatticeBlockParseCommand,
 *   Binary32OddLatticeParsedBlockArtifactDescriptor,
 *   Binary32OddLatticeParsedBlockReadRequest.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Starts strict parsing of one independently tagged BOL1 block payload. */
final class Binary32OddLatticeBlockParseCommand(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 block parser capacity must be in [1, 64]"
  )

  val tag = new BlockTag
  val errorBoundBits = UInt(32.W)
}

/** Atomic ownership outcome for one completely validated parsed BOL1 block. */
final class Binary32OddLatticeParsedBlockArtifactDescriptor(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 parsed-block capacity must be in [1, 64]"
  )

  val tag = new BlockTag
  val artifactAvailable = Bool()
  val parseStatus = StreamStatus()
  val mode = UInt(8.W)
  val scale = SInt(9.W)
  val base = SInt(64.W)
  val step = UInt(64.W)
  val bitWidth = UInt(log2Ceil(65).W)
  val bypassCount = UInt(log2Ceil(maxBlockSize + 1).W)
  val numericCount = UInt(log2Ceil(maxBlockSize + 1).W)
  val parsedBlockByteCount = UInt(64.W)
}

/** Fully tagged addressed request for one validated parsed source position. */
final class Binary32OddLatticeParsedBlockReadRequest(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 parsed-block capacity must be in [1, 64]"
  )

  val tag = new BlockTag
  val position = UInt(math.max(1, log2Ceil(maxBlockSize)).W)
}

/** Mode-neutral response for one validated parsed source position. */
final class Binary32OddLatticeParsedBlockReadResponse(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 parsed-block capacity must be in [1, 64]"
  )

  val tag = new BlockTag
  val position = UInt(math.max(1, log2Ceil(maxBlockSize)).W)
  val rawBits = UInt(32.W)
  val code = UInt(64.W)
  val bypassBits = UInt(32.W)
  val bypass = Bool()
}

/** Exact full-tag release for one validated parsed BOL1 block. */
final class Binary32OddLatticeParsedBlockRelease extends Bundle {
  val tag = new BlockTag
}
