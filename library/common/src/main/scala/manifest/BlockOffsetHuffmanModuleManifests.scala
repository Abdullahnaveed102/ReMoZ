/*
 * ReMoZ | manifest | BlockOffsetHuffmanModuleManifests
 *
 * Composition contracts for the first BOH1 hardware format boundary.
 * - Methods: headerSerializer, headerParser, treeSerializer.
 */

package modularhwcomp.manifest

/** Validated metadata carried by the fixed BOH1 frame header. */
final case class BlockOffsetHuffmanHeaderDomain(
    sampleBits: Int,
    maxFrameSamples: Int,
    maxBlockSize: Int,
    maxLeaves: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxBlockSize >= 1 && maxBlockSize <= 64)
  require(maxLeaves >= 1 && maxLeaves <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 32)
}

/** Side command that supplies counts omitted from a BOH1 tree sub-record. */
final case class BlockOffsetHuffmanTreeParseConfigDomain(
    sampleBits: Int,
    maxFrameSymbols: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSymbols >= 1 && maxFrameSymbols <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 256)
  require(maxCodeBits >= 1 && maxCodeBits <= 32)
}

/** Validated identity/count record published before preorder decoder nodes. */
final case class HuffmanTreeFrameInfoDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxNodes: Int
) extends StreamDomain {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxNodes >= 1)
}

/** One validated forward-linked preorder node for the streamed decoder. */
final case class HuffmanDecodeNodeDomain(symbolBits: Int, maxNodes: Int)
    extends StreamDomain {
  require(symbolBits >= 1)
  require(maxNodes >= 1)
}

/** Runtime frame/block contract consumed by BOH1 retention. */
final case class BlockOffsetHuffmanCodecConfigDomain(
    sampleBits: Int,
    maxFrameSamples: Int,
    maxBlockSize: Int,
    signed: Boolean
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxBlockSize >= 1 && maxBlockSize <= 64)
}

/** Bounded entropy counts used for BOH1's exact fallback decision. */
final case class BlockOffsetHuffmanCandidateDomain(
    sampleBits: Int,
    maxFrameSamples: Int,
    maxLeaves: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxLeaves >= 1 && maxLeaves <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 32)
}

/** Composition contracts for the first BOH1 hardware format boundary. */
object BlockOffsetHuffmanModuleManifests {
  import CorrectnessClass._
  import ReuseScope._
  import StallBehavior._
  import StateScope._

  private def headerDomain(
      sampleBits: Int,
      maxFrameSamples: Int,
      maxBlockSize: Int,
      maxLeaves: Int,
      maxCodeBits: Int
  ) = BlockOffsetHuffmanHeaderDomain(
    sampleBits, maxFrameSamples, maxBlockSize, maxLeaves, maxCodeBits
  )

  private def treeFormat(sampleBits: Int): FormatByteDomain =
    FormatByteDomain(1, s"BOH1-tree-$sampleBits-v1")

  def headerSerializer(
      sampleBits: Int,
      maxFrameSamples: Int = 4096,
      maxBlockSize: Int = 64,
      maxLeaves: Int = 128,
      maxCodeBits: Int = 32
  ): ModuleManifest = new ModuleManifest(
    "BlockOffsetHuffmanHeaderSerializer", 1,
    Vector(PortSchema("in", headerDomain(
      sampleBits, maxFrameSamples, maxBlockSize, maxLeaves, maxCodeBits
    ))),
    Vector(PortSchema("out", FormatByteDomain(1, "BOH1-header-v1"))),
    Frame, InternallyReserved, Exact, Some(28),
    Some("BlockOffsetHuffmanHeaderParser"),
    FormatBoundary("blockoffsethuffman")
  )

  def headerParser(
      sampleBits: Int,
      maxFrameSamples: Int = 4096,
      maxBlockSize: Int = 64,
      maxLeaves: Int = 128,
      maxCodeBits: Int = 32
  ): ModuleManifest = new ModuleManifest(
    "BlockOffsetHuffmanHeaderParser", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "BOH1-header-v1"))),
    Vector(PortSchema("out", headerDomain(
      sampleBits, maxFrameSamples, maxBlockSize, maxLeaves, maxCodeBits
    ))),
    Frame, InternallyReserved, Structural, Some(1),
    Some("BlockOffsetHuffmanHeaderSerializer"),
    FormatBoundary("blockoffsethuffman")
  )

  def treeSerializer(
      sampleBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int
  ): ModuleManifest = new ModuleManifest(
    "BlockOffsetHuffmanTreeSerializer", 1,
    Vector(PortSchema("in", HuffmanTreeRecordDomain(
      sampleBits, maxFrameSymbols, maxCodeEntries
    ))),
    Vector(PortSchema("out", treeFormat(sampleBits))),
    Frame, InternallyReserved, Exact,
    Some(2 * maxCodeEntries - 1 + maxCodeEntries * (sampleBits / 8)),
    Some("BlockOffsetHuffmanTreeParser"),
    FormatBoundary("blockoffsethuffman")
  )

  def treeParser(
      sampleBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = {
    val maxNodes = 2 * maxCodeEntries - 1
    new ModuleManifest(
      "BlockOffsetHuffmanTreeParser", 1,
      Vector(
        PortSchema("cfg", BlockOffsetHuffmanTreeParseConfigDomain(
          sampleBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
        )),
        PortSchema("in", treeFormat(sampleBits))
      ),
      Vector(
        PortSchema("info", HuffmanTreeFrameInfoDomain(
          sampleBits, maxFrameSymbols, maxNodes
        )),
        PortSchema("node", HuffmanDecodeNodeDomain(sampleBits, maxNodes))
      ),
      Frame, InternallyReserved, Structural, Some(maxNodes),
      Some("BlockOffsetHuffmanTreeSerializer"),
      FormatBoundary("blockoffsethuffman")
    )
  }

  def retentionController(
      sampleBits: Int,
      maxFrameSamples: Int,
      maxBlockSize: Int,
      maxLeaves: Int,
      maxCodeBits: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "BlockOffsetHuffmanRetentionController", 1,
    Vector(
      PortSchema("cfg", BlockOffsetHuffmanCodecConfigDomain(
        sampleBits, maxFrameSamples, maxBlockSize, signed)),
      PortSchema("in", OffsetBlockDomain(sampleBits, maxBlockSize, signed)),
      PortSchema("candidate", BlockOffsetHuffmanCandidateDomain(
        sampleBits, maxFrameSamples, maxLeaves, maxCodeBits))
    ),
    Vector(
      PortSchema("firstPass", EntropySymbolDomain(sampleBits)),
      PortSchema("decision", headerDomain(
        sampleBits, maxFrameSamples, maxBlockSize, maxLeaves, maxCodeBits)),
      PortSchema("raw", SampleDomain(sampleBits, 1, signed)),
      PortSchema("base", CodeDomain(sampleBits, 1, "BOH1-block-base")),
      PortSchema("offset", EntropySymbolDomain(sampleBits))
    ),
    Frame, InternallyReserved, Exact, Some(maxBlockSize), None,
    FamilyCore("blockoffsethuffman")
  )

  /** Complete exact UInt frame compressor with strict raw fallback. */
  def compressor(
      sampleBits: Int,
      maxFrameSamples: Int,
      maxBlockSize: Int,
      maxLeaves: Int,
      maxCodeBits: Int,
      outBytes: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "BlockOffsetHuffmanCompressor", 1,
    Vector(
      PortSchema("cfg", BlockOffsetHuffmanCodecConfigDomain(
        sampleBits, maxFrameSamples, maxBlockSize, signed)),
      PortSchema("in", SampleDomain(sampleBits, 1, signed))
    ),
    Vector(PortSchema("out", FormatByteDomain(
      outBytes,
      s"BOH1-$sampleBits-${if (signed) "signed" else "unsigned"}-v1"
    ))),
    Frame, InternallyReserved, Exact, Some(maxBlockSize),
    Some("BlockOffsetHuffmanDecompressor"),
    PipelineRecipe("blockoffsethuffman")
  )

  /** Complete validating inverse of the bounded BOH1 frame format. */
  def decompressor(
      sampleBits: Int,
      maxFrameSamples: Int,
      maxBlockSize: Int,
      maxLeaves: Int,
      maxCodeBits: Int,
      inBytes: Int,
      signed: Boolean
  ): ModuleManifest = {
    require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
    require(maxLeaves >= 1 && maxLeaves <= 128)
    require(maxCodeBits >= 1 && maxCodeBits <= 32)
    new ModuleManifest(
      "BlockOffsetHuffmanDecompressor", 1,
      Vector(PortSchema("in", FormatByteDomain(
        inBytes,
        s"BOH1-$sampleBits-${if (signed) "signed" else "unsigned"}-v1"
      ))),
      Vector(PortSchema("out", SampleDomain(sampleBits, 1, signed))),
      Frame, InternallyReserved, Exact, Some(maxBlockSize),
      Some("BlockOffsetHuffmanCompressor"),
      PipelineRecipe("blockoffsethuffman")
    )
  }
}
