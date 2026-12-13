/*
 * ReMoZ | manifest | MsbHuffmanInstanceGraphs
 *
 * Strict native data-edge graphs for the reusable MSB-first Huffman boundary.
 * - Methods: framedPrefixPackSpine, addressedFramedPrefixPackSpine,
 *   sparseLookupBitRoundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Strict native data-edge graphs for the reusable MSB-first Huffman boundary.
  *
  * These graphs name only physical ReadyValid data connections. Runtime
  * configuration, codebook/tree loading, lifecycle, status, and frame discard
  * remain visible parent-controller responsibilities.
  */
object MsbHuffmanInstanceGraphs {
  val treeDataSpineIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.msb-huffman-tree-data-spine"
  )
  val explicitCodebookByteRoundTripIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.explicit-codebook-msb-byte-round-trip"
    )
  val framedPrefixPackSpineIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.framed-prefix-pack-spine"
  )
  val addressedFramedPrefixPackSpineIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.addressed-framed-prefix-pack-spine"
    )
  val sparseLookupBitRoundTripIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.sparse-lookup-huffman-bit-round-trip"
    )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  private final case class Capacities(
      maxBits: Int,
      maxBytes: Int,
      maxNodes: Int
  )

  private def capacities(
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): Capacities = {
    val maxBits = MsbHuffmanContracts.encodedBitCapacity(
      maxFrameSymbols,
      maxCodeBits
    )
    Capacities(
      maxBits = maxBits,
      maxBytes = MsbHuffmanContracts.byteCapacity(maxBits),
      maxNodes = MsbHuffmanContracts.treeNodeCapacity(maxCodeEntries)
    )
  }

  /**
    * Direct self-terminating entropy materialization edge:
    *
    *   explicit codebook prefix encoder -> framed MSB bit-to-byte packer
    *
    * Codebook loading, frame-id configuration, status, final count metadata,
    * output storage, and any inverse-byte replay stay with the parent. In
    * particular this is forward-only: the packer's inferred count is available
    * only at the terminal bit and cannot configure a simultaneous inverse.
    */
  def framedPrefixPackSpine(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = true
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val maxBits = MsbHuffmanContracts.encodedBitCapacity(
      maxFrameSymbols,
      maxCodeBits
    )
    val encoder = entry(
      "prefix-encoder",
      MsbHuffmanContracts.huffmanPrefixEncoder(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits,
        validateCodebook
      )
    )
    val packer = entry(
      "framed-bit-to-byte",
      MsbHuffmanContracts.framedMsbEntropyBitToByte(
        maxBits,
        frameIdBits
      )
    )

    ModuleInstanceGraph.build(
      framedPrefixPackSpineIdentity,
      Vector(encoder, packer),
      Vector(
        ModuleInstanceEdge(
          encoder.identity,
          "out",
          packer.identity,
          "in"
        )
      )
    )
  }

  /**
    * Forward-only addressed entropy materialization edge:
    *
    *   stream-loaded addressed prefix encoder -> framed MSB bit-to-byte packer
    *
    * The parent supplies cfg, the complete ordered entry stream with the
    * provenance selected by validateCodebook, and the packer's frameId policy.
    * Errors and lifecycle are not graph edges. If the encoder faults after
    * emitting bits, the packer may contain an unterminated partial frame that
    * the parent must discard; there is no reciprocal addressed decoder.
    */
  def addressedFramedPrefixPackSpine(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = true
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val maxBits = MsbHuffmanContracts.encodedBitCapacity(
      maxFrameSymbols,
      maxCodeBits
    )
    val encoder = entry(
      "addressed-prefix-encoder",
      MsbHuffmanContracts.huffmanPrefixEncoderAddressed(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits,
        validateCodebook
      )
    )
    val packer = entry(
      "framed-bit-to-byte",
      MsbHuffmanContracts.framedMsbEntropyBitToByte(
        maxBits,
        frameIdBits
      )
    )

    ModuleInstanceGraph.build(
      addressedFramedPrefixPackSpineIdentity,
      Vector(encoder, packer),
      Vector(
        ModuleInstanceEdge(
          encoder.identity,
          "out",
          packer.identity,
          "in"
        )
      )
    )
  }

  /**
    * Direct sparse-table entropy round trip:
    *
    *   wide-symbol sparse encoder -> wide-symbol sparse decoder
    *
    * The parent must load equivalent ordered codebooks and configuration into
    * both nodes before admitting symbols. The graph records only the exact
    * physical bit-stream edge; codebook replication, error propagation, and
    * lifecycle recovery remain explicit parent responsibilities.
    */
  def sparseLookupBitRoundTrip(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = true
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val encoder = entry(
      "sparse-prefix-encoder",
      MsbHuffmanContracts.huffmanPrefixEncoderSparseLookup(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        frameIdBits, validateCodebook))
    val decoder = entry(
      "sparse-prefix-decoder",
      MsbHuffmanContracts.huffmanPrefixDecoderSparseLookup(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits,
        frameIdBits, validateCodebook))

    ModuleInstanceGraph.build(
      sparseLookupBitRoundTripIdentity,
      Vector(encoder, decoder),
      Vector(ModuleInstanceEdge(
        encoder.identity, "out", decoder.identity, "in")))
  }

  /**
    * Direct production-style data spine:
    *
    *   explicit codebook encoder -> counted MSB byte packer -> streamed-tree decoder
    *
    * The parent must load an equivalent explicit codebook and binary tree,
    * provide all three configurations before data starts, and keep frameId,
    * symbolCount, bitCount, and byteCount consistent. In particular, deriving
    * decoder configuration only from the packer's final info while streaming
    * directly would deadlock; a parent must know the counts ahead of time or
    * insert an explicit byte store. The graph is not an inverse declaration.
    */
  def msbTreeDataSpine(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = true
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val bounds = capacities(
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits
    )
    val encoder = entry(
      "prefix-encoder",
      MsbHuffmanContracts.huffmanPrefixEncoder(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits,
        validateCodebook
      )
    )
    val packer = entry(
      "bit-to-byte",
      MsbHuffmanContracts.msbEntropyBitToByte(
        bounds.maxBits,
        frameIdBits
      )
    )
    val treeDecoder = entry(
      "tree-byte-decoder",
      MsbHuffmanContracts.huffmanTreeMsbByteDecoder(
        symbolBits,
        maxFrameSymbols,
        bounds.maxNodes,
        bounds.maxBytes,
        frameIdBits
      )
    )

    ModuleInstanceGraph.build(
      treeDataSpineIdentity,
      Vector(encoder, packer, treeDecoder),
      Vector(
        ModuleInstanceEdge(
          encoder.identity,
          "out",
          packer.identity,
          "in"
        ),
        ModuleInstanceEdge(
          packer.identity,
          "out",
          treeDecoder.identity,
          "in"
        )
      )
    )
  }

  /**
    * Exact canonical-byte forward round trip:
    *
    *   encoder -> bit-to-byte -> byte-to-bit -> explicit-codebook decoder
    *
    * The parent must atomically provide equivalent books to both prefix stages
    * and the same nonzero bitCount to both byte adapters before symbols enter.
    * The byte language requires zero low padding in the final byte. Error,
    * abort, reset, and partial-output discard policies are deliberately not
    * hidden by this data-only graph.
    */
  def explicitCodebookByteRoundTrip(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = true
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val bounds = capacities(
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits
    )
    val encoder = entry(
      "prefix-encoder",
      MsbHuffmanContracts.huffmanPrefixEncoder(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits,
        validateCodebook
      )
    )
    val packer = entry(
      "bit-to-byte",
      MsbHuffmanContracts.msbEntropyBitToByte(
        bounds.maxBits,
        frameIdBits
      )
    )
    val unpacker = entry(
      "byte-to-bit",
      MsbHuffmanContracts.msbByteToEntropyBit(
        bounds.maxBits,
        frameIdBits
      )
    )
    val decoder = entry(
      "prefix-decoder",
      MsbHuffmanContracts.huffmanPrefixDecoder(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits
      )
    )

    ModuleInstanceGraph.build(
      explicitCodebookByteRoundTripIdentity,
      Vector(encoder, packer, unpacker, decoder),
      Vector(
        ModuleInstanceEdge(
          encoder.identity,
          "out",
          packer.identity,
          "in"
        ),
        ModuleInstanceEdge(
          packer.identity,
          "out",
          unpacker.identity,
          "in"
        ),
        ModuleInstanceEdge(
          unpacker.identity,
          "out",
          decoder.identity,
          "in"
        )
      )
    )
  }
}
