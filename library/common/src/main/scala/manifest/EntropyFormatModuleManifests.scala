/*
 * ReMoZ | manifest | EntropyFormatModuleManifests
 *
 * Typed catalog entries for the first complete SZ3 entropy-format boundary.
 * - Methods: sparseHuffmanArtifactStoreAddressed, sparseHuffmanArtifactProducerStreamed,
 *   sparseHuffmanArtifactProducedStore.
 */

package modularhwcomp.manifest

/** Semantic domains introduced by the reusable-tree and SZ3 format boundary. */
final case class HuffmanTreeRecordDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxCodeEntries: Int
) extends StreamDomain {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
}

/** Exact weighted entropy size for one bounded sparse codebook. */
final case class HuffmanEntropyBitCountDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(symbolBits >= 1 && maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeBits >= 1)
}

/** Narrow configuration and descriptor for addressed sparse-Huffman artifacts. */
final case class SparseHuffmanArtifactDescriptorDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxCodeEntries: Int,
    metadataBits: Int
) extends StreamDomain {
  require(symbolBits >= 1 && maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && metadataBits >= 1)
}
/** Narrow command for symbol-stream-to-artifact construction. */
final case class SparseHuffmanArtifactBuildConfigDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxCodeEntries: Int,
    metadataBits: Int
) extends StreamDomain {
  require(symbolBits >= 1 && maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && metadataBits >= 1)
}

/** Selects analysis-only completion or reuse for tree and payload encoding. */
case object SparseHuffmanArtifactReuseCommandDomain extends StreamDomain

/** Scalar completion token emitted after every selected artifact phase. */
case object SparseHuffmanArtifactCompletionDomain extends StreamDomain


/** One indexed sparse-symbol frequency entry with exact frame markers. */
final case class SparseSymbolFrequencyEntryDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxCodeEntries: Int
) extends StreamDomain {
  require(symbolBits >= 1 && maxFrameSymbols >= 1 && maxCodeEntries >= 1)
}


/** One creation-order tree node annotated with its preorder visit index. */
final case class HuffmanTreePreorderEntryDomain(
    symbolBits: Int,
    maxCodeEntries: Int
) extends StreamDomain {
  require(symbolBits >= 1 && maxCodeEntries >= 1)
}

/** One indexed creation-order Huffman node with exact frame markers. */
final case class HuffmanTreeNodeEntryDomain(
    symbolBits: Int,
    maxCodeEntries: Int
) extends StreamDomain {
  require(symbolBits >= 1 && maxCodeEntries >= 1)
}

final case class Sz3HuffmanTreeMetadataDomain(
    maxFrameSymbols: Int,
    maxCodeEntries: Int
) extends StreamDomain {
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
}

final case class EntropyByteConfigDomain(maxBits: Int)
    extends StreamDomain {
  require(maxBits >= 1)
}

final case class EntropyByteFrameInfoDomain(maxBits: Int)
    extends StreamDomain {
  require(maxBits >= 1)
}

final case class Sz3StagedPayloadDescriptorDomain(
    maxSamples: Int,
    maxTreeBytes: Int,
    maxEntropyBytes: Int
) extends StreamDomain {
  require(maxSamples >= 1)
  require(maxTreeBytes >= 1)
  require(maxEntropyBytes >= 1)
}

final case class Sz3ExternalZstdDescriptorDomain(
    maxStagedBytes: Int,
    maxCompressedBytes: Int
) extends StreamDomain {
  require(maxStagedBytes >= 1)
  require(maxCompressedBytes >= 1)
}

final case class Sz3ExternalZstdReadConfigDomain(
    maxCompressedBytes: Int
) extends StreamDomain {
  require(maxCompressedBytes >= 1)
}

final case class Sz3FileEnvelopeDescriptorDomain(
    maxPayloadBytes: Int,
    maxConfigBytes: Int
) extends StreamDomain {
  require(maxPayloadBytes >= 1)
  require(maxConfigBytes >= 0)
}

final case class Sz3FileReadConfigDomain(maxFileBytes: Int)
    extends StreamDomain {
  require(maxFileBytes >= 16)
}

/**
  * Typed catalog entries for the first complete SZ3 entropy-format boundary.
  *
  * Keeping these factories together makes the distinction visible: Huffman
  * topology and MSB byte packing are generic primitives; preorder arrays,
  * staged payloads, Zstd wrappers, and file envelopes are SZ3 format modules.
  */
object EntropyFormatModuleManifests {
  import CorrectnessClass._
  import ReuseScope._
  import StallBehavior._
  import StateScope._

  def sparseHuffmanArtifactStoreAddressed(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int
  ): ModuleManifest = ModuleManifest(
    "SparseHuffmanArtifactStoreAddressed",
    1,
    Vector(
      PortSchema("cfg", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("histogram", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries)),
      PortSchema("codebook", HuffmanCodebookEntryDomain(
        symbolBits, maxCodeEntries, maxCodeBits)),
      PortSchema("tree", HuffmanTreeNodeEntryDomain(
        symbolBits, maxCodeEntries))
    ),
    Vector(
      PortSchema("descriptor", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("histogramOut", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries)),
      PortSchema("codebookOut", HuffmanCodebookEntryDomain(
        symbolBits, maxCodeEntries, maxCodeBits)),
      PortSchema("treeOut", HuffmanTreeNodeEntryDomain(
        symbolBits, maxCodeEntries))
    ),
    Frame,
    InternallyReserved,
    Exact,
    None,
    Some("SparseHuffmanArtifactStoreAddressed"),
    GenericPrimitive
  )

  /**
    * Narrow-stream producer for a sparse Huffman histogram, tree, and
    * codebook. Unlike the older record builders, no complete tree or
    * codebook is exposed as one wide transaction.
    */
  def sparseHuffmanArtifactProducerStreamed(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int
  ): ModuleManifest = ModuleManifest(
    "SparseHuffmanArtifactProducerStreamed",
    1,
    Vector(
      PortSchema("cfg", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("histogram", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries))
    ),
    Vector(
      PortSchema("cfg", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("histogramOut", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries)),
      PortSchema("treeOut", HuffmanTreeNodeEntryDomain(
        symbolBits, maxCodeEntries)),
      PortSchema("codebookOut", HuffmanCodebookEntryDomain(
        symbolBits, maxCodeEntries, maxCodeBits))
    ),
    Frame,
    InternallyReserved,
    Exact,
    None,
    None,
    GenericPrimitive
  )

  /** Producer connected directly to the addressed, explicitly stored artifact. */
  def sparseHuffmanArtifactProducedStore(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int
  ): ModuleManifest = ModuleManifest(
    "SparseHuffmanArtifactProducedStore",
    1,
    Vector(
      PortSchema("cfg", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("histogram", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries))
    ),
    Vector(
      PortSchema("descriptor", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("histogramOut", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries)),
      PortSchema("treeOut", HuffmanTreeNodeEntryDomain(
        symbolBits, maxCodeEntries)),
      PortSchema("codebookOut", HuffmanCodebookEntryDomain(
        symbolBits, maxCodeEntries, maxCodeBits))
    ),
    Frame,
    InternallyReserved,
    Exact,
    None,
    None,
    GenericPrimitive
  )
  /**
    * Symbol frame connected through streamed histogram construction into the
    * exact addressed sparse-Huffman artifact store.
    */
  def sparseHuffmanSymbolStreamArtifactStore(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int
  ): ModuleManifest = ModuleManifest(
    "SparseHuffmanSymbolStreamArtifactStore",
    1,
    Vector(
      PortSchema("cfg", SparseHuffmanArtifactBuildConfigDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("in", EntropySymbolDomain(symbolBits))
    ),
    Vector(
      PortSchema("descriptor", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("histogramOut", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries)),
      PortSchema("treeOut", HuffmanTreeNodeEntryDomain(
        symbolBits, maxCodeEntries)),
      PortSchema("codebookOut", HuffmanCodebookEntryDomain(
        symbolBits, maxCodeEntries, maxCodeBits))
    ),
    Frame,
    InternallyReserved,
    Exact,
    None,
    None,
    GenericPrimitive
  )


  /** Contract-identical symbol-to-artifact composition using BRAM counting. */
  def sparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int
  ): ModuleManifest = sparseHuffmanSymbolStreamArtifactStore(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    metadataBits
  ).copy(name = "SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram")

  def sparseHuffmanEntropyBitCountAddressed(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int
  ): ModuleManifest = ModuleManifest(
    "SparseHuffmanEntropyBitCountAddressed",
    1,
    Vector(
      PortSchema("descriptor", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("histogram", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries)),
      PortSchema("codebook", HuffmanCodebookEntryDomain(
        symbolBits, maxCodeEntries, maxCodeBits))
    ),
    Vector(PortSchema("out", HuffmanEntropyBitCountDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits))),
    Frame,
    InternallyReserved,
    Exact,
    Some(1),
    None,
    GenericPrimitive
  )

  def sparseHuffmanArtifactStoredEntropyCounter(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int
  ): ModuleManifest = ModuleManifest(
    "SparseHuffmanArtifactStoredEntropyCounter",
    1,
    Vector(
      PortSchema("cfg", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("histogram", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries)),
      PortSchema("codebook", HuffmanCodebookEntryDomain(
        symbolBits, maxCodeEntries, maxCodeBits)),
      PortSchema("tree", HuffmanTreeNodeEntryDomain(
        symbolBits, maxCodeEntries))
    ),
    Vector(PortSchema("out", HuffmanEntropyBitCountDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits))),
    Frame,
    InternallyReserved,
    Exact,
    Some(1),
    None,
    GenericPrimitive
  )

  def sparseHuffmanTreePreorderAddressed(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      metadataBits: Int
  ): ModuleManifest = ModuleManifest(
    "SparseHuffmanTreePreorderAddressed",
    1,
    Vector(
      PortSchema("descriptor", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("tree", HuffmanTreeNodeEntryDomain(
        symbolBits, maxCodeEntries))
    ),
    Vector(PortSchema("out", HuffmanTreePreorderEntryDomain(
      symbolBits, maxCodeEntries))),
    Frame,
    InternallyReserved,
    Structural,
    None,
    None,
    GenericPrimitive
  )

  def sparseHuffmanPrefixEncoderReadClient(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int
  ): ModuleManifest = {
    require(symbolBits >= 1 && symbolBits <= 8)
    ModuleManifest(
      "SparseHuffmanPrefixEncoderReadClient",
      1,
      Vector(
        PortSchema("descriptor", SparseHuffmanArtifactDescriptorDomain(
          symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
        PortSchema("codebook", HuffmanCodebookEntryDomain(
          symbolBits, maxCodeEntries, maxCodeBits)),
        PortSchema("in", EntropySymbolDomain(symbolBits))
      ),
      Vector(PortSchema("out", EntropyBitDomain)),
      Frame,
      InternallyReserved,
      Exact,
      Some(maxCodeBits + 1),
      Some("HuffmanPrefixDecoder"),
      GenericPrimitive
    )
  }

  /**
    * Serializes entropy counting, tree traversal, and prefix encoding over one
    * addressed artifact store. Read addresses are transport details; these
    * semantic ports describe the stored records shared by all three phases.
    */
  def sparseHuffmanArtifactPhaseScheduler(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int
  ): ModuleManifest = ModuleManifest(
    "SparseHuffmanArtifactPhaseScheduler",
    1,
    Vector(
      PortSchema("descriptor", SparseHuffmanArtifactDescriptorDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, metadataBits)),
      PortSchema("histogram", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries)),
      PortSchema("codebook", HuffmanCodebookEntryDomain(
        symbolBits, maxCodeEntries, maxCodeBits)),
      PortSchema("tree", HuffmanTreeNodeEntryDomain(
        symbolBits, maxCodeEntries)),
      PortSchema("reuse", SparseHuffmanArtifactReuseCommandDomain),
      PortSchema("symbols", EntropySymbolDomain(symbolBits))
    ),
    Vector(
      PortSchema("entropy", HuffmanEntropyBitCountDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits)),
      PortSchema("preorder", HuffmanTreePreorderEntryDomain(
        symbolBits, maxCodeEntries)),
      PortSchema("bits", EntropyBitDomain),
      PortSchema("complete", SparseHuffmanArtifactCompletionDomain)
    ),
    Frame,
    InternallyReserved,
    Exact,
    None,
    None,
    GenericPrimitive
  )


  def boundedHuffmanTreeBuilder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxAlphabetSize: Int,
      maxCodeEntries: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedHuffmanTreeBuilder",
    1,
    Vector(PortSchema("in", SymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxAlphabetSize
    ))),
    Vector(PortSchema("out", HuffmanTreeRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Frame,
    InternallyReserved,
    Structural,
    Some(1),
    None,
    GenericPrimitive
  )

  def boundedSparseHuffmanTreeBuilder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseHuffmanTreeBuilder",
    1,
    Vector(PortSchema("in", SparseSymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Vector(PortSchema("out", HuffmanTreeRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Frame,
    InternallyReserved,
    Structural,
    Some(1),
    None,
    GenericPrimitive
  )

  def boundedSparseHuffmanTreeBuilderIterative(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseHuffmanTreeBuilderIterative",
    1,
    Vector(PortSchema("in", SparseSymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Vector(PortSchema("out", HuffmanTreeRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Frame,
    InternallyReserved,
    Structural,
    Some(1),
    None,
    GenericPrimitive
  )

  def boundedSparseHistogramRecordValidator(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseHistogramRecordValidator",
    1,
    Vector(PortSchema("in", SparseSymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Vector(PortSchema("out", SparseSymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Frame,
    InternallyReserved,
    Exact,
    Some(1),
    None,
    GenericPrimitive
  )

  def huffmanTreeToCodebook(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "HuffmanTreeToCodebook",
    1,
    Vector(PortSchema("in", HuffmanTreeRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Vector(PortSchema("out", HuffmanCodebookDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
    ))),
    Frame,
    InternallyReserved,
    Structural,
    Some(1),
    None,
    GenericPrimitive
  )

  def huffmanTreeToCodebookParentTable(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "HuffmanTreeToCodebookParentTable",
    1,
    Vector(PortSchema("in", HuffmanTreeRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Vector(PortSchema("out", HuffmanCodebookDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
    ))),
    Frame,
    InternallyReserved,
    Structural,
    Some(1),
    None,
    GenericPrimitive
  )

  def boundedHuffmanBuildArtifactBuilder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxAlphabetSize: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedHuffmanBuildArtifactBuilder",
    1,
    Vector(PortSchema("in", SymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxAlphabetSize
    ))),
    Vector(
      PortSchema("codebook", HuffmanCodebookDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
      )),
      PortSchema("tree", HuffmanTreeRecordDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries
      ))
    ),
    Frame,
    InternallyReserved,
    Structural,
    Some(2),
    None,
    GenericPrimitive
  )

  def boundedSparseHuffmanBuildArtifactBuilder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseHuffmanBuildArtifactBuilder",
    1,
    Vector(PortSchema("in", SparseSymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Vector(
      PortSchema("codebook", HuffmanCodebookDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
      )),
      PortSchema("tree", HuffmanTreeRecordDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries
      ))
    ),
    Frame,
    InternallyReserved,
    Structural,
    Some(2),
    None,
    GenericPrimitive
  )

  def boundedSparseHuffmanBuildArtifactBuilderIterative(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseHuffmanBuildArtifactBuilderIterative",
    1,
    Vector(PortSchema("in", SparseSymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Vector(
      PortSchema("codebook", HuffmanCodebookDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
      )),
      PortSchema("tree", HuffmanTreeRecordDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries
      ))
    ),
    Frame,
    InternallyReserved,
    Structural,
    Some(2),
    None,
    GenericPrimitive
  )

  def boundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated",
    1,
    Vector(PortSchema("in", SparseSymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Vector(
      PortSchema("codebook", HuffmanCodebookDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
      )),
      PortSchema("tree", HuffmanTreeRecordDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries
      ))
    ),
    Frame,
    InternallyReserved,
    Structural,
    Some(2),
    None,
    GenericPrimitive
  )

  def sparseHuffmanEntropyBitCount(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "SparseHuffmanEntropyBitCount",
    1,
    Vector(
      PortSchema("histogram", SparseSymbolHistogramRecordDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries)),
      PortSchema("codebook", HuffmanCodebookDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits))
    ),
    Vector(PortSchema("out", HuffmanEntropyBitCountDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits))),
    Frame,
    InternallyReserved,
    Exact,
    Some(1),
    None,
    GenericPrimitive
  )

  def msbEntropyBitToByte(maxBits: Int): ModuleManifest =
    ModuleManifest(
      "MsbEntropyBitToByte",
      1,
      Vector(
        PortSchema("cfg", EntropyByteConfigDomain(maxBits)),
        PortSchema("in", EntropyBitDomain)
      ),
      Vector(
        PortSchema("out", ByteDomain(1)),
        PortSchema("info", EntropyByteFrameInfoDomain(maxBits))
      ),
      Frame,
      InternallyReserved,
      Exact,
      Some(2),
      Some("MsbByteToEntropyBit"),
      GenericPrimitive
    )

  def msbByteToEntropyBit(maxBits: Int): ModuleManifest =
    ModuleManifest(
      "MsbByteToEntropyBit",
      1,
      Vector(
        PortSchema("cfg", EntropyByteConfigDomain(maxBits)),
        PortSchema("in", ByteDomain(1))
      ),
      Vector(PortSchema("out", EntropyBitDomain)),
      Frame,
      InternallyReserved,
      Exact,
      Some(8),
      Some("MsbEntropyBitToByte"),
      GenericPrimitive
    )

  def sz3HuffmanTreePreorderAdapter(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3HuffmanTreePreorderAdapter",
    1,
    Vector(PortSchema("in", HuffmanTreeRecordDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries
    ))),
    Vector(PortSchema("out", Sz3HuffmanTreeMetadataDomain(
      maxFrameSymbols, maxCodeEntries
    ))),
    Frame,
    InternallyReserved,
    Exact,
    Some(1),
    None,
    FormatBoundary("sz3")
  )

  def sz3HuffmanTreeSerializer(
      maxFrameSymbols: Int,
      maxCodeEntries: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3HuffmanTreeSerializer",
    1,
    Vector(PortSchema("in", Sz3HuffmanTreeMetadataDomain(
      maxFrameSymbols, maxCodeEntries
    ))),
    Vector(PortSchema(
      "out", FormatByteDomain(1, "sz3-huffman-tree")
    )),
    Frame,
    InternallyReserved,
    Exact,
    None,
    Some("Sz3HuffmanTreeParser"),
    FormatBoundary("sz3")
  )

  def sz3HuffmanTreeParser(
      maxFrameSymbols: Int,
      maxCodeEntries: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3HuffmanTreeParser",
    1,
    Vector(PortSchema(
      "in", FormatByteDomain(1, "sz3-huffman-tree")
    )),
    Vector(PortSchema("out", Sz3HuffmanTreeMetadataDomain(
      maxFrameSymbols, maxCodeEntries
    ))),
    Frame,
    InternallyReserved,
    Exact,
    Some(1),
    Some("Sz3HuffmanTreeSerializer"),
    FormatBoundary("sz3")
  )

  def sz3TwoPassEntropyController(
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3TwoPassEntropyController",
    2,
    Vector(
      PortSchema("cfg", SparseSymbolHistogramConfigDomain(
        16, maxFrameSymbols, maxCodeEntries
      )),
      PortSchema("in", Sz3QuantizationIndexDomain)
    ),
    Vector(
      PortSchema("codebook", HuffmanCodebookDomain(
        16, maxFrameSymbols, maxCodeEntries, maxCodeBits
      )),
      PortSchema("tree", HuffmanTreeRecordDomain(
        16, maxFrameSymbols, maxCodeEntries
      )),
      PortSchema("replay", Sz3QuantizationIndexDomain)
    ),
    Frame,
    InternallyReserved,
    Structural,
    None,
    None,
    FamilyCore("sz3")
  )

  def sz3StagedPayloadAssembler(
      maxSamples: Int,
      maxTreeBytes: Int,
      maxEntropyBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3StagedPayloadAssembler",
    1,
    Vector(
      PortSchema("cfg", Sz3StagedPayloadDescriptorDomain(
        maxSamples, maxTreeBytes, maxEntropyBytes
      )),
      PortSchema("unpredictable", FormatByteDomain(
        1, "sz3-unpredictable-int32"
      )),
      PortSchema("tree", FormatByteDomain(1, "sz3-huffman-tree")),
      PortSchema("entropy", ByteDomain(1))
    ),
    Vector(PortSchema("out", FormatByteDomain(
      1, "sz3-staged-payload"
    ))),
    Frame,
    InternallyReserved,
    Exact,
    None,
    None,
    FormatBoundary("sz3")
  )

  def sz3ExternalZstdWrapperWriter(
      maxStagedBytes: Int,
      maxCompressedBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3ExternalZstdWrapperWriter",
    1,
    Vector(
      PortSchema("cfg", Sz3ExternalZstdDescriptorDomain(
        maxStagedBytes, maxCompressedBytes
      )),
      PortSchema("compressed", FormatByteDomain(1, "zstd-frame"))
    ),
    Vector(PortSchema("out", FormatByteDomain(
      1, "sz3-zstd-wrapper"
    ))),
    Frame,
    InternallyReserved,
    Exact,
    None,
    Some("Sz3ExternalZstdWrapperReader"),
    FormatBoundary("sz3")
  )

  def sz3ExternalZstdWrapperReader(
      maxStagedBytes: Int,
      maxCompressedBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3ExternalZstdWrapperReader",
    1,
    Vector(
      PortSchema("cfg", Sz3ExternalZstdReadConfigDomain(
        maxCompressedBytes
      )),
      PortSchema("in", FormatByteDomain(1, "sz3-zstd-wrapper"))
    ),
    Vector(
      PortSchema("descriptor", Sz3ExternalZstdDescriptorDomain(
        maxStagedBytes, maxCompressedBytes
      )),
      PortSchema("compressed", FormatByteDomain(1, "zstd-frame"))
    ),
    Frame,
    InternallyReserved,
    Exact,
    Some(2),
    Some("Sz3ExternalZstdWrapperWriter"),
    FormatBoundary("sz3")
  )

  def sz3FileEnvelopeWriter(
      maxPayloadBytes: Int,
      maxConfigBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3FileEnvelopeWriter",
    1,
    Vector(
      PortSchema("cfg", Sz3FileEnvelopeDescriptorDomain(
        maxPayloadBytes, maxConfigBytes
      )),
      PortSchema("payload", FormatByteDomain(1, "sz3-zstd-wrapper")),
      PortSchema("savedConfig", FormatByteDomain(1, "sz3-saved-config"))
    ),
    Vector(PortSchema("out", FormatByteDomain(1, "sz3-file"))),
    Frame,
    InternallyReserved,
    Exact,
    None,
    Some("Sz3FileEnvelopeReader"),
    FormatBoundary("sz3")
  )

  def sz3FileEnvelopeReader(
      maxPayloadBytes: Int,
      maxConfigBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3FileEnvelopeReader",
    1,
    Vector(
      PortSchema("cfg", Sz3FileReadConfigDomain(
        16 + maxPayloadBytes + maxConfigBytes
      )),
      PortSchema("in", FormatByteDomain(1, "sz3-file"))
    ),
    Vector(
      PortSchema("descriptor", Sz3FileEnvelopeDescriptorDomain(
        maxPayloadBytes, maxConfigBytes
      )),
      PortSchema("payload", FormatByteDomain(1, "sz3-zstd-wrapper")),
      PortSchema("savedConfig", FormatByteDomain(1, "sz3-saved-config"))
    ),
    Frame,
    InternallyReserved,
    Exact,
    Some(3),
    Some("Sz3FileEnvelopeWriter"),
    FormatBoundary("sz3")
  )
}
