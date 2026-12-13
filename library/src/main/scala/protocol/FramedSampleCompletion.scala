/*
 * ReMoZ | protocol | FramedSampleCompletion
 * Completion pulse for a validated sample frame.
 */

package modularhwcomp.protocol

import chisel3._

/**
  * Completion pulse for a validated sample frame.
  *
  * `acceptedSamples` counts logical scalars, not physical stream beats. The
  * producer emits this record only when the frame's final output beat fires.
  */
class FramedSampleCompletion extends Bundle {
  val acceptedSamples = UInt(64.W)
}
