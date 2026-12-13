/*
 * ReMoZ | protocol | Sz3Binary32StagedCodecTypes
 *
 * Typed command for one numeric IEEE-binary32 SZ3 staged frame.
 * - Definitions: Sz3Binary32SampleToStagedConfig, Sz3Binary32DecodedStagedFrameInfo.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Typed command for one numeric IEEE-binary32 SZ3 staged frame. */
class Sz3Binary32SampleToStagedConfig(
    val maxSamples: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val sampleCount = UInt(log2Ceil(maxSamples + 1).W)
  val errorBoundBits = UInt(32.W)
}

/** Validated binary32 descriptor published before reconstructed samples. */
class Sz3Binary32DecodedStagedFrameInfo(
    val maxSamples: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxSamples >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val sampleCount = UInt(log2Ceil(maxSamples + 1).W)
  val errorBoundBits = UInt(32.W)
}
