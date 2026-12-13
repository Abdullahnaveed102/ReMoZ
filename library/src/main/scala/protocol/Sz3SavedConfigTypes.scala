/*
 * ReMoZ | protocol | Sz3SavedConfigTypes
 *
 * Total-length context for parsing one bounded pre-Zstd SZ3 staged payload.
 * - Definitions: Sz3StagedPayloadReadConfig, Sz3SavedConfig1D, Sz3SavedConfigReadConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Total-length context for parsing one bounded pre-Zstd SZ3 staged payload.
  *
  * The staged record has no outer length field of its own. On the reference
  * path this count comes from the eight-byte prefix removed by the external
  * Zstd wrapper.
  */
class Sz3StagedPayloadReadConfig(
    val maxStagedBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxStagedBytes >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val stagedByteCount = UInt(log2Ceil(maxStagedBytes + 1).W)
}

/**
  * Exact project-local 1-D subset of SZ3's trailing saved configuration.
  *
  * `sampleCount` is serialized twice by SZ3: first as a bit-width-sized vector
  * and again as a native little-endian size_t. The serializer derives both
  * copies from this field; the parser requires the two byte copies to agree.
  * Floating-point values are carried as raw IEEE-754 bits so this format layer
  * does not perform floating-point arithmetic.
  */
class Sz3SavedConfig1D(
    val maxSamples: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxSamples >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val sampleCount = UInt(log2Ceil(maxSamples + 1).W)
  val compressionAlgorithm = UInt(8.W)
  val errorBoundMode = UInt(8.W)
  val absoluteErrorBoundBits = UInt(64.W)
  val lorenzo = Bool()
  val lorenzo2 = Bool()
  val regression = Bool()
  val regression2 = Bool()
  val openmp = Bool()
  val dataType = UInt(8.W)
  val quantbinCount = UInt(32.W)
  val blockSize = UInt(32.W)
  val predictionDimension = UInt(8.W)
}

/** Expected byte length and identity for a saved-config parser transaction. */
class Sz3SavedConfigReadConfig(
    val maxConfigBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxConfigBytes >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val configByteCount = UInt(log2Ceil(maxConfigBytes + 1).W)
}
