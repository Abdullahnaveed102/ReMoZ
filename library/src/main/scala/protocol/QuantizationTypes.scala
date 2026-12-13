/*
 * ReMoZ | protocol | QuantizationTypes
 *
 * Frame-scoped step used by paired block quantization modules.
 * - Definitions: BlockStepConfig.
 */

package modularhwcomp.protocol

import chisel3._

/** Frame-scoped step used by paired block quantization modules. */
class BlockStepConfig extends Bundle {
  val frameId   = UInt(16.W)
  val quantStep = UInt(32.W)
}
