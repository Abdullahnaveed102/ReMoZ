/*
 * ReMoZ | coding | EmitBlockDeltaZigZagCores
 *
 * Emits the selected UInt16 restartable-delta encoder for characterization.
 * - RTL emitters: EmitBlockDeltaZigZagEncoderUInt16, EmitBlockDeltaZigZagDecoderUInt16.
 */

package modularhwcomp.coding

/** Emits the selected UInt16 restartable-delta encoder for characterization. */
object EmitBlockDeltaZigZagEncoderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockDeltaZigZagEncoder(
      sampleBits = 16, maxBlockSize = 64, signedData = false),
    Array("--target-dir", "build/block_delta_zigzag_encoder_uint16")
  )
}

/** Emits the selected UInt16 restartable-delta inverse for characterization. */
object EmitBlockDeltaZigZagDecoderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockDeltaZigZagDecoder(
      sampleBits = 16, maxBlockSize = 64, signedData = false),
    Array("--target-dir", "build/block_delta_zigzag_decoder_uint16")
  )
}
