/*
 * ReMoZ | protocol | SzpFp32Types
 *
 * Floating arithmetic configuration for the selected upstream SZp profile.
 * - Definitions: SzpFp32ArithmeticConfig, SzpFp32CodecConfig, SzpFp32DecodedHeader.
 */

package modularhwcomp.protocol

import chisel3._

/** Floating arithmetic configuration for the selected upstream SZp profile. */
class SzpFp32ArithmeticConfig extends Bundle {
  val frameId = UInt(16.W)
  val errorBoundBits = UInt(32.W)
}

/** Complete command for the selected upstream SZp FP32 block-64 profile. */
class SzpFp32CodecConfig extends Bundle {
  val frame = new FrameCommand
  val errorBoundBits = UInt(32.W)
}

/** Validated fields from the selected upstream SZp FP32 16-byte prefix. */
class SzpFp32DecodedHeader extends Bundle {
  val errorBoundBits = UInt(32.W)
  val firstQuantBits = UInt(32.W)
}
