/*
 * ReMoZ | bdp | EmitBlockDeltaPackCompressorBaseline
 *
 * Emits the wide packed-block baseline retained for measured comparison.
 * - RTL emitter: EmitBlockDeltaPackCompressorBaselineUInt16.
 */

package modularhwcomp.pipelines.blockdeltapack

/** Emits the wide packed-block baseline retained for measured comparison. */
object EmitBlockDeltaPackCompressorBaselineUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockDeltaPackCompressor(
      sampleBits = 16, maxBlockSize = 64, outBytes = 4,
      signedData = false, useDirectSerializer = false),
    Array("--target-dir", "build/block_delta_pack_compressor_baseline_uint16")
  )
}
