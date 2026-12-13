/*
 * ReMoZ | protocol | SzxFp32CodecTypes
 *
 * Complete selected-profile command for upstream-compatible SZx FP32.
 * - Definitions: SzxFp32CodecConfig.
 */

package modularhwcomp.protocol

import chisel3._

/** Complete selected-profile command for upstream-compatible SZx FP32. */
class SzxFp32CodecConfig extends Bundle {
  val frame = new FrameCommand
  val errorBoundBits = UInt(32.W)
}
