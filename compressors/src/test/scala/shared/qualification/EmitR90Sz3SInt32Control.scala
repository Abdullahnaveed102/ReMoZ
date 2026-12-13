/*
 * ReMoZ | shared / qualification | EmitR90Sz3SInt32Control
 *
 * Generate the signed 32-bit SZ3 reference configuration.
 * - Keep this export separate from the FP32 implementation.
 */

package modularhwcomp.pipelines.qualification

import chisel3.stage.ChiselStage
import modularhwcomp.pipelines.sz3._

/** Additive control emission; never updates old selected SZ3 build RTL. */
object EmitR90Sz3SInt32Control extends App {
  require(args.length == 2, "encoder|decoder target-directory")
  require(args(0) == "encoder" || args(0) == "decoder")
  (new ChiselStage).emitVerilog(
    if (args(0) == "encoder") new Sz3AmdCompressedZstdCompressor(
      maxSamples = 4096, maxCodeEntries = 49, maxCodeBits = 16, maxStagedBytes = 32768)
    else new Sz3AmdCompressedZstdDecompressor(
      maxSamples = 4096, maxCodeEntries = 49, maxCodeBits = 16, maxStagedBytes = 32768),
    Array("--target-dir", args(1)))
}
