/*
 * ReMoZ | protocol | Sz3StagedCodecTypes
 *
 * Command for the bounded signed-int32 sample-to-staged SZ3 composition.
 * - Definitions: Sz3SampleToStagedConfig, Sz3StagedFrameInfo, Sz3DecodedStagedFrameInfo.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Command for the bounded signed-int32 sample-to-staged SZ3 composition.
  *
  * Entropy symbols are discovered by the sparse histogram; the caller does not
  * need to predict a contiguous quantization-index range. The compressor's
  * static `maxCodeEntries` parameter remains the explicit bound on distinct
  * symbols in one frame.
  */
class Sz3SampleToStagedConfig(
    val maxSamples: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val sampleCount = UInt(log2Ceil(maxSamples + 1).W)
  val absErrorBound = UInt(32.W)
}

/**
  * Count-before-byte result for one generated pre-Zstd staged payload.
  *
  * The external Zstd boundary needs the total staged byte count before it can
  * associate a compressed frame with the uncompressed payload. The composed
  * compressor therefore releases this record before its first output byte.
  */
class Sz3StagedFrameInfo(
    val maxSamples: Int,
    val maxStagedBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxSamples >= 1)
  require(maxStagedBytes >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val sampleCount = UInt(log2Ceil(maxSamples + 1).W)
  val stagedByteCount = UInt(log2Ceil(maxStagedBytes + 1).W)
}

/**
  * Validated metadata published before staged decoding releases samples.
  *
  * A complete file-level controller uses this record to cross-check the
  * independently serialized saved configuration. Keeping the handshake ahead
  * of sample replay prevents a malformed outer/inner metadata pair from
  * leaking partially reconstructed output.
  */
class Sz3DecodedStagedFrameInfo(
    val maxSamples: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxSamples >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val sampleCount = UInt(log2Ceil(maxSamples + 1).W)
  val absErrorBound = UInt(32.W)
}
