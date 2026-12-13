/*
 * ReMoZ | peh | PredictiveEscapeTreeFormat
 *
 * PEH1 specialization of the reusable compact preorder tree serializer.
 * - Definitions: PredictiveEscapeTreeSerializer,
 *   PredictiveEscapeTreePreorderByteSerializer, PredictiveEscapeTreeParser.
 */

package modularhwcomp.formats.predictiveescapehuffman

import modularhwcomp.formats.blockoffsethuffman.{
  BlockOffsetHuffmanTreeParser,
  BlockOffsetHuffmanTreeSerializer,
  HuffmanTreePreorderByteSerializer
}

/**
  * PEH1 specialization of the reusable compact preorder tree serializer.
  *
  * Every node contributes one tag byte. A leaf contributes one additional
  * byte whose high bit is zero and whose low seven bits carry the dense PEH1
  * symbol, giving the exact `3 * leafCount - 1` section size used by candidate
  * selection and header validation.
  */
class PredictiveEscapeTreeSerializer(
    maxFrameSymbols: Int = 4096,
    maxCodeEntries: Int = 128,
    frameIdBits: Int = 16,
    validateLeafUniqueness: Boolean = true,
    validateInput: Boolean = true
) extends BlockOffsetHuffmanTreeSerializer(
      sampleBits = 8,
      maxFrameSymbols = maxFrameSymbols,
      maxCodeEntries = maxCodeEntries,
      frameIdBits = frameIdBits,
      validateLeafUniqueness = validateLeafUniqueness,
      validateInput = validateInput,
      symbolBits = 7
    )

/**
  * PEH1's streamed tree-byte boundary for addressed artifact traversal.
  *
  * Unlike [[PredictiveEscapeTreeSerializer]], this path never accepts or
  * copies a complete tree record. It converts one validated preorder node at
  * a time into PEH1's exact tag-plus-seven-bit-symbol representation.
  */
class PredictiveEscapeTreePreorderByteSerializer(
    maxCodeEntries: Int = 128
) extends HuffmanTreePreorderByteSerializer(
      symbolBits = 7,
      sampleBits = 8,
      maxCodeEntries = maxCodeEntries
    )

/**
  * Strict PEH1 inverse for the one-byte seven-bit preorder tree grammar.
  *
  * The shared parser validates topology, declared sizes, depth, unique leaves,
  * framing, and zero padding in the unused symbol bit before replaying decoder
  * nodes. The wrapper only freezes PEH1's symbol width and byte representation.
  */
class PredictiveEscapeTreeParser(
    maxFrameSymbols: Int = 4096,
    maxCodeEntries: Int = 128,
    maxCodeBits: Int = 127,
    frameIdBits: Int = 16
) extends BlockOffsetHuffmanTreeParser(
      sampleBits = 8,
      maxFrameSymbols = maxFrameSymbols,
      maxCodeEntries = maxCodeEntries,
      maxCodeBits = maxCodeBits,
      frameIdBits = frameIdBits,
      symbolBits = 7
    )

object EmitPredictiveEscapeTreeSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeTreeSerializer(
      maxFrameSymbols = 64,
      maxCodeEntries = 64,
      validateLeafUniqueness = false,
      validateInput = false
    ),
    Array("--target-dir", "build/predictive_escape_tree_serializer")
  )
}

object EmitPredictiveEscapeTreeParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeTreeParser(
      maxFrameSymbols = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    ),
    Array("--target-dir", "build/predictive_escape_tree_parser")
  )
}

object EmitPredictiveEscapeTreePreorderByteSerializer128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeTreePreorderByteSerializer(128),
    Array(
      "--target-dir",
      "build/predictive_escape_tree_preorder_byte_serializer_128"
    )
  )
}
