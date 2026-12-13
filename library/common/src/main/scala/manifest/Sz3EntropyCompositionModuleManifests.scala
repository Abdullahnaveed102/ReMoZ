/*
 * ReMoZ | manifest | Sz3EntropyCompositionModuleManifests
 *
 * Typed catalog entries for the composed SZ3 entropy middle layer.
 * - Methods: framedMsbEntropyBitToByte, huffmanMsbByteDecoder, sz3HuffmanTreeToCodebook.
 */

package modularhwcomp.manifest

/** Identity-only command for a self-terminating entropy-bit packer. */
final case class EntropyBitPackConfigDomain(frameIdBits: Int = 16)
    extends StreamDomain {
  require(frameIdBits >= 1)
}

/** Physical-byte extent used with a logical symbol-count codebook. */
final case class EntropyByteCountConfigDomain(maxBytes: Int)
    extends StreamDomain {
  require(maxBytes >= 1)
}

/**
  * Typed catalog entries for the composed SZ3 entropy middle layer.
  *
  * The packer and byte decoder remain generic primitives. Tree recovery and
  * staged parsing own SZ3's serialized format, while the bounded forward
  * controller is family-specific scheduling over otherwise reusable cores.
  */
object Sz3EntropyCompositionModuleManifests {
  import CorrectnessClass._
  import ReuseScope._
  import StallBehavior._
  import StateScope._

  def framedMsbEntropyBitToByte(maxBits: Int): ModuleManifest =
    ModuleManifest(
      "FramedMsbEntropyBitToByte",
      1,
      Vector(
        PortSchema("cfg", EntropyBitPackConfigDomain()),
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
      None,
      GenericPrimitive
    )

  def huffmanMsbByteDecoder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      maxBytes: Int
  ): ModuleManifest = ModuleManifest(
    "HuffmanMsbByteDecoder",
    1,
    Vector(
      PortSchema("codebook", HuffmanCodebookDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
      )),
      PortSchema("cfg", EntropyByteCountConfigDomain(maxBytes)),
      PortSchema("in", ByteDomain(1))
    ),
    Vector(PortSchema("out", EntropySymbolDomain(symbolBits))),
    Frame,
    InternallyReserved,
    Exact,
    Some(8),
    None,
    GenericPrimitive
  )

  def sz3HuffmanTreeToCodebook(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3HuffmanTreeToCodebook",
    1,
    Vector(PortSchema("in", Sz3HuffmanTreeMetadataDomain(
      maxFrameSymbols, maxCodeEntries
    ))),
    Vector(PortSchema("out", HuffmanCodebookDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
    ))),
    Frame,
    InternallyReserved,
    Exact,
    Some(1),
    Some("Sz3HuffmanTreePreorderAdapter"),
    FormatBoundary("sz3")
  )

  def sz3BoundedEntropyEncoder(
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = {
    val maxBits = maxFrameSymbols * maxCodeBits
    ModuleManifest(
      "Sz3BoundedEntropyEncoder",
      2,
      Vector(
        PortSchema("cfg", SparseSymbolHistogramConfigDomain(
          16, maxFrameSymbols, maxCodeEntries
        )),
        PortSchema("in", Sz3QuantizationIndexDomain)
      ),
      Vector(
        PortSchema("tree", Sz3HuffmanTreeMetadataDomain(
          maxFrameSymbols, maxCodeEntries
        )),
        PortSchema("info", EntropyByteFrameInfoDomain(maxBits)),
        PortSchema("out", ByteDomain(1))
      ),
      Frame,
      InternallyReserved,
      Exact,
      None,
      None,
      FamilyCore("sz3")
    )
  }

  def sz3StagedEntropyReader(
      maxSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      maxEntropyBytes: Int,
      maxStagedBytes: Int
  ): ModuleManifest = {
    val maxTreeBytes = 13 + 7 * (2 * maxCodeEntries - 1)
    ModuleManifest(
      "Sz3StagedEntropyReader",
      1,
      Vector(
        PortSchema("cfg", Sz3StagedPayloadReadConfigDomain(
          maxStagedBytes
        )),
        PortSchema("in", FormatByteDomain(1, "sz3-staged-payload"))
      ),
      Vector(
        PortSchema("descriptor", Sz3StagedPayloadDescriptorDomain(
          maxSamples, maxTreeBytes, maxEntropyBytes
        )),
        PortSchema("unpredictable", FormatByteDomain(
          1, "sz3-unpredictable-int32"
        )),
        PortSchema("index", Sz3QuantizationIndexDomain)
      ),
      Frame,
      InternallyReserved,
      Exact,
      Some(3),
      None,
      FormatBoundary("sz3")
    )
  }
}
