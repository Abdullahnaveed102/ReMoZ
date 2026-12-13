/*
 * ReMoZ | protocol | EntropyTypes
 *
 * One unsigned entropy symbol with exact frame markers.
 * - Definitions: EntropySymbolBeat, EntropyBitBeat, SymbolHistogramConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** One unsigned entropy symbol with exact frame markers. */
class EntropySymbolBeat(val symbolBits: Int) extends Bundle {
  require(symbolBits >= 1)

  val symbol     = UInt(symbolBits.W)
  val frameStart = Bool()
  val frameEnd   = Bool()

}

/** One entropy-coded bit, transferred most-significant code bit first. */
class EntropyBitBeat extends Bundle {
  val bit        = Bool()
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/**
  * Starts one bounded histogram pass over a contiguous unsigned alphabet.
  *
  * `alphabetOffset` names the first represented symbol and `alphabetSize`
  * selects the valid prefix of the fixed-capacity frequency vector.
  */
class SymbolHistogramConfig(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxAlphabetSize: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxAlphabetSize >= 1)
  require(maxAlphabetSize <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  val frameId        = UInt(frameIdBits.W)
  val symbolCount    = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val alphabetOffset = UInt(symbolBits.W)
  val alphabetSize   = UInt(log2Ceil(maxAlphabetSize + 1).W)

}

/** Canonical whole-frame frequency record produced by the bounded counter. */
class SymbolHistogramRecord(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxAlphabetSize: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxAlphabetSize >= 1)
  require(maxAlphabetSize <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  val frameId        = UInt(frameIdBits.W)
  val symbolCount    = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val alphabetOffset = UInt(symbolBits.W)
  val alphabetSize   = UInt(log2Ceil(maxAlphabetSize + 1).W)
  val frequencies    =
    Vec(maxAlphabetSize, UInt(log2Ceil(maxFrameSymbols + 1).W))

}

/**
  * Starts one bounded histogram pass over an unrestricted unsigned symbol set.
  *
  * Unlike `SymbolHistogramConfig`, this command does not reserve a contiguous
  * numeric window. The implementation discovers at most `maxEntries` distinct
  * symbols while retaining their absolute values.
  */
class SparseSymbolHistogramConfig(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxEntries >= 1)
  require(maxEntries <= maxFrameSymbols)
  require(maxEntries <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
}
/**
  * Scalar description published before a streamed sparse histogram.
  *
  * Active entries follow as ordered SparseSymbolFrequencyBeat transfers.
  * symbolOffset is the smallest active symbol and stateNum is the inclusive
  * active range plus the reserved zero state used by sparse-Huffman clients.
  * Separating these scalars from the entries avoids a frame-wide vector port.
  */
class SparseSymbolHistogramSummary(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxEntries >= 1 && maxEntries <= maxFrameSymbols)
  require(maxEntries <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val entryCount = UInt(log2Ceil(maxEntries + 1).W)
  val symbolOffset = UInt(symbolBits.W)
  val stateNum = UInt((symbolBits + 1).W)
}

/** One absolute symbol and its nonzero whole-frame occurrence count. */
class SparseSymbolFrequency(
    val symbolBits: Int,
    val maxFrameSymbols: Int
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)

  val symbol = UInt(symbolBits.W)
  val frequency = UInt(log2Ceil(maxFrameSymbols + 1).W)
}

/**
  * Canonical sparse histogram with active entries sorted by absolute symbol.
  *
  * The active prefix contains `entryCount` strictly increasing symbols with
  * nonzero frequencies. Every inactive lane is zero, which gives downstream
  * tree builders one deterministic representation independent of input order.
  */
class SparseSymbolHistogramRecord(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxEntries: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxEntries >= 1)
  require(maxEntries <= maxFrameSymbols)
  require(maxEntries <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val entryCount = UInt(log2Ceil(maxEntries + 1).W)
  val entries =
    Vec(maxEntries, new SparseSymbolFrequency(symbolBits, maxFrameSymbols))
}

/**
  * One explicit prefix-code entry.
  *
  * `code` is right aligned. Its `bitLength` low bits are emitted from the most
  * significant bit of that length toward bit zero.
  */
class HuffmanCodeEntry(val symbolBits: Int, val maxCodeBits: Int)
    extends Bundle {
  require(symbolBits >= 1)
  require(maxCodeBits >= 1)

  val symbol    = UInt(symbolBits.W)
  val code      = UInt(maxCodeBits.W)
  val bitLength = UInt(log2Ceil(maxCodeBits + 1).W)

}

/**
  * Bounded externally prepared Huffman/prefix codebook for one frame.
  *
  * The active prefix contains `entryCount` entries; every inactive lane must
  * be zero. Keeping tree construction outside this record lets software,
  * firmware, or a later hardware builder provide the same checked boundary.
  */
class HuffmanCodebook(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(maxCodeBits >= 1)
  require(frameIdBits >= 1)

  val frameId     = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val entryCount  = UInt(log2Ceil(maxCodeEntries + 1).W)
  val entries     =
    Vec(maxCodeEntries, new HuffmanCodeEntry(symbolBits, maxCodeBits))

}

/** Narrow command used to load an addressed Huffman codebook. */
class HuffmanCodebookLoadConfig(
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val entryCount = UInt(log2Ceil(maxCodeEntries + 1).W)
}

/**
  * One ordered entry in a narrow addressed-codebook load transaction.
  *
  * The explicit index and frame markers make truncation, duplication, and
  * reordering visible without transporting a complete codebook in one cycle.
  */
class HuffmanCodebookEntryBeat(
    val symbolBits: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int
) extends Bundle {
  require(symbolBits >= 1)
  require(maxCodeEntries >= 1)
  require(maxCodeBits >= 1)

  val index = UInt(math.max(1, log2Ceil(maxCodeEntries)).W)
  val entry = new HuffmanCodeEntry(symbolBits, maxCodeBits)
  val frameStart = Bool()
  val frameEnd = Bool()
}
/**
  * Frame command for a streamed, memory-backed binary prefix-tree decoder.
  *
  * The tree itself follows on a separate node stream. Keeping the command
  * narrow avoids carrying a complete codebook or tree through one Decoupled
  * transaction and lets format adapters load validated trees incrementally.
  */
class HuffmanTreeDecodeConfig(
    val maxFrameSymbols: Int,
    val maxNodes: Int,
    val maxBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxFrameSymbols >= 1)
  require(maxNodes >= 1)
  require(maxBytes >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val nodeCount = UInt(log2Ceil(maxNodes + 1).W)
  val byteCount = UInt(log2Ceil(maxBytes + 1).W)
  // Zero preserves the legacy byte-count-only contract. A nonzero value is
  // authoritative and must end exactly on the final decoded symbol.
  val bitCount = UInt(log2Ceil(maxBytes * 8 + 1).W)
}

/**
  * One preorder node for the generic streamed prefix-tree decoder.
  *
  * Internal nodes carry zero in `symbol` and forward-only child indices.
  * Leaf nodes carry an absolute symbol and canonical zero child indices.
  * Exact frame markers make truncation and accidental tree concatenation
  * detectable at this reusable boundary.
  */
class HuffmanDecodeNode(
    val symbolBits: Int,
    val maxNodes: Int
) extends Bundle {
  require(symbolBits >= 1)
  require(maxNodes >= 1)

  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))

  val index = UInt(nodeIndexBits.W)
  val terminal = Bool()
  val left = UInt(nodeIndexBits.W)
  val right = UInt(nodeIndexBits.W)
  val symbol = UInt(symbolBits.W)
  val frameStart = Bool()
  val frameEnd = Bool()
}

/** Identity and bounds published before a streamed prefix-tree node frame. */
class HuffmanTreeFrameInfo(
    val maxFrameSymbols: Int,
    val maxNodes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(maxFrameSymbols >= 1)
  require(maxNodes >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val symbolCount = UInt(log2Ceil(maxFrameSymbols + 1).W)
  val nodeCount = UInt(log2Ceil(maxNodes + 1).W)
}

