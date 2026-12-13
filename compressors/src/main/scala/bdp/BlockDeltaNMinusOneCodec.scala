/*
 * ReMoZ | bdp | BlockDeltaNMinusOneCodec
 *
 * Exact BDN1 closest baseline for BDP1.
 * - Definitions: BlockDeltaNMinusOneCompressor, BlockDeltaNMinusOneDecompressor,
 *   EmitBlockDeltaNMinusOneCompressorUInt16.
 */

package modularhwcomp.pipelines.blockdeltapack

import chisel3.stage.ChiselStage

/**
  * Exact BDN1 closest baseline for BDP1.
  *
  * BDN1 keeps the production restartable adjacent-delta and ZigZag transform,
  * but the block anchor is implicit lane zero and only the N-1 real deltas are
  * serialized. The class is intentionally a thin recipe over the same reusable
  * scheduler, collector, delta, fixed-width, and transport modules as BDP1.
  */
class BlockDeltaNMinusOneCompressor(
    sampleBits: Int = 16,
    maxBlockSize: Int = 64,
    outBytes: Int = 4,
    signedData: Boolean = false,
    moduleId: Int = 622
) extends BlockDeltaPackCompressor(
  sampleBits = sampleBits,
  maxBlockSize = maxBlockSize,
  outBytes = outBytes,
  signedData = signedData,
  useDirectSerializer = true,
  formatMagic = "BDN1",
  omitAnchorLane = true,
  moduleId = moduleId
)

/** Strict validating inverse of BlockDeltaNMinusOneCompressor. */
class BlockDeltaNMinusOneDecompressor(
    sampleBits: Int = 16,
    maxBlockSize: Int = 64,
    inBytes: Int = 4,
    signedData: Boolean = false,
    moduleId: Int = 623
) extends BlockDeltaPackDecompressor(
  sampleBits = sampleBits,
  maxBlockSize = maxBlockSize,
  inBytes = inBytes,
  signedData = signedData,
  formatMagic = "BDN1",
  omitAnchorLane = true,
  moduleId = moduleId
)

object EmitBlockDeltaNMinusOneCompressorUInt16 extends App {
  (new ChiselStage).emitVerilog(
    new BlockDeltaNMinusOneCompressor(),
    Array("--target-dir", "build/block_delta_n_minus_one_compressor_uint16")
  )
}

object EmitBlockDeltaNMinusOneDecompressorUInt16 extends App {
  (new ChiselStage).emitVerilog(
    new BlockDeltaNMinusOneDecompressor(),
    Array("--target-dir", "build/block_delta_n_minus_one_decompressor_uint16")
  )
}
