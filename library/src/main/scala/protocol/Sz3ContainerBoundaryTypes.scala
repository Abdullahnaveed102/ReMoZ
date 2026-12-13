/*
 * ReMoZ | protocol | Sz3ContainerBoundaryTypes
 *
 * Outer-size context needed to split an SZ3 Zstd wrapper on decode.
 * - Definitions: Sz3ExternalZstdReadConfig, Sz3FileEnvelopeDescriptor, Sz3FileReadConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Outer-size context needed to split an SZ3 Zstd wrapper on decode. */
class Sz3ExternalZstdReadConfig(
    val maxCompressedBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxCompressedBytes >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val wrappedByteCount =
    UInt(log2Ceil(maxCompressedBytes + 8 + 1).W)
}

/** Length contract for SZ3's outer file envelope and saved-config tail. */
class Sz3FileEnvelopeDescriptor(
    val maxPayloadBytes: Int,
    val maxConfigBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxPayloadBytes >= 1)
  require(maxConfigBytes >= 0)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val payloadByteCount = UInt(log2Ceil(maxPayloadBytes + 1).W)
  val configByteCount =
    UInt(math.max(1, log2Ceil(maxConfigBytes + 1)).W)
}

/** Total-file context used when parsing the 16-byte SZ3 outer header. */
class Sz3FileReadConfig(
    val maxFileBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxFileBytes >= 16)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val fileByteCount = UInt(log2Ceil(maxFileBytes + 1).W)
}
