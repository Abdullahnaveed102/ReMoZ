/*
 * ReMoZ | protocol | Sz3ExternalZstdTypes
 *
 * Terminal response from an external Zstd compression/decompression engine.
 * - Definitions: Sz3ExternalZstdCompletion.
 */

package modularhwcomp.protocol

import chisel3._

/**
  * Terminal response from an external Zstd compression/decompression engine.
  *
  * On `Success`, the descriptor repeats both byte extents so a controller can
  * reject a response belonging to another transaction before forwarding any
  * bytes. A failed transaction carries no output byte stream; its status is
  * propagated into the enclosing SZ3 frame result.
  */
class Sz3ExternalZstdCompletion(
    val maxStagedBytes: Int,
    val maxCompressedBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxStagedBytes >= 1)
  require(maxCompressedBytes >= 1)
  require(frameIdBits >= 1)

  val descriptor = new Sz3ExternalZstdDescriptor(
    maxStagedBytes,
    maxCompressedBytes,
    frameIdBits
  )
  val status = StreamStatus()
}
