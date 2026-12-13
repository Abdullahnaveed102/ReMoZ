/*
 * ReMoZ | boh | EmitBlockOffsetHuffmanFormats
 *
 * UInt16 BOH1 format-boundary emitters for lint and later characterization.
 * - RTL emitters: EmitBlockOffsetHuffmanHeaderSerializerUInt16,
 *   EmitBlockOffsetHuffmanHeaderParserUInt16, EmitBlockOffsetHuffmanTreeSerializerUInt16.
 */

package modularhwcomp.formats.blockoffsethuffman

/** UInt16 BOH1 format-boundary emitters for lint and later characterization. */
object EmitBlockOffsetHuffmanHeaderSerializerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanHeaderSerializer(),
    Array("--target-dir", "build/block_offset_huffman_header_serializer_u16")
  )
}

object EmitBlockOffsetHuffmanHeaderParserUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanHeaderParser(sampleBits = 16),
    Array("--target-dir", "build/block_offset_huffman_header_parser_u16")
  )
}

object EmitBlockOffsetHuffmanTreeSerializerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanTreeSerializer(),
    Array("--target-dir", "build/block_offset_huffman_tree_serializer_u16")
  )
}

object EmitBlockOffsetHuffmanTreeParserUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanTreeParser(),
    Array("--target-dir", "build/block_offset_huffman_tree_parser_u16")
  )
}

/** Generic compact-tree profiles sized for HPEZ's measured 150-symbol frame. */
object EmitCompactHuffmanTreePreorderByteSerializerUInt16x256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanTreePreorderByteSerializer(
      symbolBits = 16,
      sampleBits = 16,
      maxCodeEntries = 256),
    Array(
      "--target-dir",
      "build/compact_huffman_tree_preorder_byte_serializer_u16x256")
  )
}

object EmitCompactHuffmanTreeParserUInt16x256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanTreeParser(
      sampleBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 16,
      frameIdBits = 16,
      symbolBits = 16),
    Array(
      "--target-dir",
      "build/compact_huffman_tree_parser_u16x256")
  )
}
