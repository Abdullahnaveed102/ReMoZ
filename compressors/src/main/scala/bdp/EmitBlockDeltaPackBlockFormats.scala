/*
 * ReMoZ | bdp | EmitBlockDeltaPackBlockFormats
 *
 * Emits the UInt16 BDP1 block writer for isolated characterization.
 * - RTL emitters: EmitBlockDeltaPackBlockSerializerUInt16,
 *   EmitBlockDeltaPackBlockParserUInt16.
 */

package modularhwcomp.formats.blockdeltapack

/** Emits the UInt16 BDP1 block writer for isolated characterization. */
object EmitBlockDeltaPackBlockSerializerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockDeltaPackBlockSerializer(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/block_delta_pack_block_serializer_uint16")
  )
}

/** Emits the UInt16 BDP1 validating block reader for characterization. */
object EmitBlockDeltaPackBlockParserUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockDeltaPackBlockParser(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/block_delta_pack_block_parser_uint16")
  )
}
