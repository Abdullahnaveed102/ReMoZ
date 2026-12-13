/*
 * ReMoZ | protocol | IntCodecTypes
 *
 * Validated fields shared by the project's 24-byte integer-file wrappers.
 * - Definitions: IntCodecDecodedHeader.
 */

package modularhwcomp.protocol

import chisel3._

/**
  * Validated fields shared by the project's 24-byte integer-file wrappers.
  *
  * Formats select their own four-byte magic, while width, raw byte count, and
  * encoded payload byte count retain one reusable hardware contract.
  */
class IntCodecDecodedHeader extends Bundle {
  val elementBits  = UInt(7.W)
  val sourceBytes  = UInt(64.W)
  val payloadBytes = UInt(64.W)
}
