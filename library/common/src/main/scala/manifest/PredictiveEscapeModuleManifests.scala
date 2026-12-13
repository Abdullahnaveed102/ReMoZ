/*
 * ReMoZ | manifest | PredictiveEscapeModuleManifests
 *
 * Typed composition catalog for PEH1's first semantic implementation pass.
 * - Methods: denseSideSplitter, denseSideJoiner, mapper.
 */

package modularhwcomp.manifest

import modularhwcomp.protocol.PredictiveEscapeStorage

/** Atomic dense code and optional ordered side value before stream separation. */
final case class DenseSideAtomDomain(
    denseBits: Int,
    sideBits: Int
) extends StreamDomain {
  require(denseBits >= 1 && sideBits >= 1)
}

/** Frame configuration for a bounded, restartable predictive mapping. */
final case class PredictiveEscapeConfigDomain(
    bits: Int,
    signed: Boolean,
    maxFrameSamples: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(bits))
  require(maxFrameSamples >= 1)
}

/** Scalar descriptor for a stored PEH1 frame, including datatype semantics. */
final case class PredictiveEscapeAddressedFrameMetadataDomain(
    bits: Int,
    signed: Boolean,
    maxFrameSamples: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(bits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
}

/** External frame command plus PEH1 error and restart parameters. */
final case class PredictiveEscapeCodecConfigDomain(
    bits: Int,
    signed: Boolean,
    maxFrameSamples: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(bits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
}

/** Compact fixed-width form of the generic bounded dense/side frame record. */
final case class FixedWidthDenseSideStoredFrameDomain(
    denseBits: Int,
    sideBits: Int,
    maxDenseItems: Int,
    maxSideItems: Int,
    metadataBits: Int
) extends StreamDomain {
  require(denseBits >= 1 && sideBits >= 1)
  require(maxDenseItems >= 1)
  require(maxSideItems >= 1 && maxSideItems <= maxDenseItems)
  require(metadataBits >= 1)
}

/** Validated PEH1 sparse-Huffman artifacts plus the exact entropy bit count. */
final case class PredictiveEscapeEntropyAnalysisDomain(
    bits: Int,
    signed: Boolean,
    maxFrameSamples: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(bits))
  require(maxFrameSamples >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1)
}

/** PEH1 artifacts annotated with exact costs and the selected payload mode. */
final case class PredictiveEscapeSelectedCandidateDomain(
    bits: Int,
    signed: Boolean,
    maxFrameSamples: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(bits))
  require(maxFrameSamples >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1)
}

/** Scalar PEH1 costs and selected mode without retained Huffman records. */
final case class PredictiveEscapeCandidateDecisionDomain(
    bits: Int,
    signed: Boolean,
    maxFrameSamples: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(bits))
  require(maxFrameSamples >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1)
}


/** Validated metadata carried by PEH1's frozen 40-byte frame header. */
final case class PredictiveEscapeHeaderDomain(
    bits: Int,
    signed: Boolean,
    maxFrameSamples: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(bits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)
}

/** Count command for parsing one exact PEH1 compact preorder tree section. */
final case class PredictiveEscapeTreeParseConfigDomain(
    maxFrameSamples: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)
}

/** Typed composition catalog for PEH1's first semantic implementation pass. */
object PredictiveEscapeModuleManifests {
  import CorrectnessClass._
  import ReuseScope._
  import StallBehavior._
  import StateScope._

  def denseSideSplitter(
      denseBits: Int,
      sideBits: Int
  ): ModuleManifest = new ModuleManifest(
    "DenseSideSplitter", 1,
    Vector(PortSchema("in", DenseSideAtomDomain(denseBits, sideBits))),
    Vector(
      PortSchema("dense", DenseSideDenseDomain(denseBits)),
      PortSchema("side", DenseSideValueDomain(sideBits))
    ),
    Beat, InternallyReserved, Exact, Some(2),
    Some("DenseSideJoiner"), GenericPrimitive
  )

  def denseSideJoiner(
      denseBits: Int,
      sideBits: Int
  ): ModuleManifest = new ModuleManifest(
    "DenseSideJoiner", 1,
    Vector(
      PortSchema("dense", DenseSideDenseDomain(denseBits)),
      PortSchema("side", DenseSideValueDomain(sideBits))
    ),
    Vector(PortSchema("out", DenseSideAtomDomain(denseBits, sideBits))),
    Beat, FullyStallable, Exact, Some(1),
    Some("DenseSideSplitter"), GenericPrimitive
  )

  def mapper(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeMapper", 1,
    Vector(
      PortSchema("config", PredictiveEscapeConfigDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("in", SampleDomain(bits, 1, signed))
    ),
    Vector(PortSchema("out", DenseSideAtomDomain(7, bits))),
    Frame, FullyStallable, AbsoluteErrorBound("E"), Some(1),
    Some("PredictiveEscapeReconstructor"),
    FamilyCore("predictiveescapehuffman")
  )

  def reconstructor(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeReconstructor", 1,
    Vector(
      PortSchema("config", PredictiveEscapeConfigDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("in", DenseSideAtomDomain(7, bits))
    ),
    Vector(PortSchema("out", SampleDomain(bits, 1, signed))),
    Frame, FullyStallable, AbsoluteErrorBound("E"), Some(1),
    Some("PredictiveEscapeMapper"),
    FamilyCore("predictiveescapehuffman")
  )

  def fixedWidthFramePacker(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      metadataBits: Int
  ): ModuleManifest = new ModuleManifest(
    "FixedWidthDenseSideFramePacker", 1,
    Vector(PortSchema("in", DenseSideStoredFrameDomain(
      denseBits, sideBits, maxDenseItems, maxSideItems, metadataBits))),
    Vector(PortSchema("out", FixedWidthDenseSideStoredFrameDomain(
      denseBits, sideBits, maxDenseItems, maxSideItems, metadataBits))),
    Frame, FullyStallable, Exact, Some(1),
    Some("FixedWidthDenseSideFrameUnpacker"), GenericPrimitive
  )

  def fixedWidthFrameUnpacker(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      metadataBits: Int
  ): ModuleManifest = new ModuleManifest(
    "FixedWidthDenseSideFrameUnpacker", 1,
    Vector(PortSchema("in", FixedWidthDenseSideStoredFrameDomain(
      denseBits, sideBits, maxDenseItems, maxSideItems, metadataBits))),
    Vector(PortSchema("out", DenseSideStoredFrameDomain(
      denseBits, sideBits, maxDenseItems, maxSideItems, metadataBits))),
    Frame, FullyStallable, Exact, Some(1),
    Some("FixedWidthDenseSideFramePacker"), GenericPrimitive
  )

  def frameWriter(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeFrameWriter", 1,
    Vector(
      PortSchema("config", PredictiveEscapeConfigDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("in", DenseSideAtomDomain(7, bits))
    ),
    Vector(PortSchema("out", DenseSideStoredFrameDomain(
      7,
      bits,
      maxFrameSamples,
      maxFrameSamples,
      PredictiveEscapeStorage.metadataBits(maxFrameSamples)
    ))),
    Frame, InternallyReserved, Structural, Some(2),
    Some("PredictiveEscapeFrameReader"),
    FamilyCore("predictiveescapehuffman")
  )

  def frameStoreAddressed(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeFrameStoreAddressed", 1,
    Vector(
      PortSchema("config", PredictiveEscapeConfigDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("in", DenseSideAtomDomain(7, bits))
    ),
    Vector(
      PortSchema("descriptor", PredictiveEscapeAddressedFrameMetadataDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("dense", DenseSideDenseDomain(7)),
      PortSchema("side", DenseSideValueDomain(bits))
    ),
    Frame, InternallyReserved, Structural, None, None,
    FamilyCore("predictiveescapehuffman")
  )

  def frameReader(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeFrameReader", 1,
    Vector(PortSchema("in", DenseSideStoredFrameDomain(
      7,
      bits,
      maxFrameSamples,
      maxFrameSamples,
      PredictiveEscapeStorage.metadataBits(maxFrameSamples)
    ))),
    Vector(
      PortSchema("config", PredictiveEscapeConfigDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("out", DenseSideAtomDomain(7, bits))
    ),
    Frame, InternallyReserved, Structural,
    Some(2 * maxFrameSamples + 1),
    Some("PredictiveEscapeFrameWriter"),
    FamilyCore("predictiveescapehuffman")
  )

  def rawFrameWriter(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeRawFrameWriter", 1,
    Vector(
      PortSchema("config", PredictiveEscapeConfigDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("in", SampleDomain(bits, 1, signed))
    ),
    Vector(PortSchema("out", DenseSideStoredFrameDomain(
      bits,
      1,
      maxFrameSamples,
      1,
      PredictiveEscapeStorage.metadataBits(maxFrameSamples)
    ))),
    Frame, InternallyReserved, Exact, Some(2),
    Some("PredictiveEscapeRawFrameReader"),
    FamilyCore("predictiveescapehuffman")
  )

  def rawFrameReader(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeRawFrameReader", 1,
    Vector(PortSchema("in", DenseSideStoredFrameDomain(
      bits,
      1,
      maxFrameSamples,
      1,
      PredictiveEscapeStorage.metadataBits(maxFrameSamples)
    ))),
    Vector(
      PortSchema("config", PredictiveEscapeConfigDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("out", SampleDomain(bits, 1, signed))
    ),
    Frame, InternallyReserved, Exact,
    Some(maxFrameSamples + 1),
    Some("PredictiveEscapeRawFrameWriter"),
    FamilyCore("predictiveescapehuffman")
  )

  def entropyAnalyzer(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeEntropyAnalyzer", 1,
    Vector(PortSchema("in", DenseSideStoredFrameDomain(
      7,
      bits,
      maxFrameSamples,
      maxFrameSamples,
      PredictiveEscapeStorage.metadataBits(maxFrameSamples)
    ))),
    Vector(PortSchema("out", PredictiveEscapeEntropyAnalysisDomain(
      bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))),
    Frame, InternallyReserved, Exact, None, None,
    FamilyCore("predictiveescapehuffman")
  )

  def entropyAnalyzerAddressed(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeEntropyAnalyzerAddressed", 1,
    Vector(PortSchema("in", DenseSideStoredFrameDomain(
      7,
      bits,
      maxFrameSamples,
      maxFrameSamples,
      PredictiveEscapeStorage.metadataBits(maxFrameSamples)
    ))),
    Vector(PortSchema("out", PredictiveEscapeEntropyAnalysisDomain(
      bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))),
    Frame, InternallyReserved, Exact, None, None,
    FamilyCore("predictiveescapehuffman")
  )


  def entropyAnalyzerReadClient(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeEntropyAnalyzerReadClient", 1,
    Vector(
      PortSchema("descriptor", PredictiveEscapeAddressedFrameMetadataDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("dense", DenseSideDenseDomain(7))
    ),
    Vector(PortSchema("out", PredictiveEscapeEntropyAnalysisDomain(
      bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))),
    Frame, InternallyReserved, Exact, None, None,
    FamilyCore("predictiveescapehuffman")
  )

  def storedEntropyAnalyzer(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeStoredEntropyAnalyzer", 1,
    Vector(
      PortSchema("config", PredictiveEscapeConfigDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("in", DenseSideAtomDomain(7, bits))
    ),
    Vector(PortSchema("out", PredictiveEscapeEntropyAnalysisDomain(
      bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))),
    Frame, InternallyReserved, Exact, None, None,
    FamilyCore("predictiveescapehuffman")
  )
  def candidateSelector(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeCandidateSelector", 1,
    Vector(PortSchema("in", PredictiveEscapeEntropyAnalysisDomain(
      bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))),
    Vector(PortSchema("out", PredictiveEscapeSelectedCandidateDomain(
      bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))),
    Frame, FullyStallable, Exact, Some(1), None,
    FamilyCore("predictiveescapehuffman")
  )

  def candidateSelectorAddressed(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeCandidateSelectorAddressed", 1,
    Vector(
      PortSchema("descriptor", SparseHuffmanArtifactDescriptorDomain(
        7, maxFrameSamples, maxCodeEntries, metadataBits)),
      PortSchema("entropy", HuffmanEntropyBitCountDomain(
        7, maxFrameSamples, maxCodeEntries, maxCodeBits))
    ),
    Vector(PortSchema("out", PredictiveEscapeCandidateDecisionDomain(
      bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))),
    Frame, InternallyReserved, Exact, Some(1), None,
    FamilyCore("predictiveescapehuffman")
  )


  private def headerDomain(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): PredictiveEscapeHeaderDomain = PredictiveEscapeHeaderDomain(
    bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)

  private def headerFormat(bits: Int, signed: Boolean): FormatByteDomain =
    FormatByteDomain(
      1,
      s"PEH1-header-$bits-${if (signed) "signed" else "unsigned"}-v1"
    )

  def headerBuilder(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeHeaderBuilder", 1,
    Vector(
      PortSchema("config", PredictiveEscapeConfigDomain(
        bits, signed, maxFrameSamples)),
      PortSchema("selected", PredictiveEscapeSelectedCandidateDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))
    ),
    Vector(PortSchema("out", headerDomain(
      bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))),
    Frame, InternallyReserved, Exact, Some(1),
    Some("PredictiveEscapeHeaderParser"),
    FormatBoundary("predictiveescapehuffman")
  )

  def headerSerializer(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeHeaderSerializer", 1,
    Vector(PortSchema("in", headerDomain(
      bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))),
    Vector(PortSchema("out", headerFormat(bits, signed))),
    Frame, InternallyReserved, Exact, Some(40),
    Some("PredictiveEscapeHeaderParser"),
    FormatBoundary("predictiveescapehuffman")
  )

  def headerParser(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeHeaderParser", 1,
    Vector(PortSchema("in", headerFormat(bits, signed))),
    Vector(PortSchema("out", headerDomain(
      bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))),
    Frame, InternallyReserved, Structural, Some(1),
    Some("PredictiveEscapeHeaderSerializer"),
    FormatBoundary("predictiveescapehuffman")
  )

  def treeSerializer(
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeTreeSerializer", 1,
    Vector(PortSchema("in", HuffmanTreeRecordDomain(
      7, maxFrameSamples, maxCodeEntries))),
    Vector(PortSchema("out", FormatByteDomain(1, "PEH1-tree-7-v1"))),
    Frame, InternallyReserved, Exact, Some(3 * maxCodeEntries - 1),
    Some("PredictiveEscapeTreeParser"),
    FormatBoundary("predictiveescapehuffman")
  )

  def treeParser(
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = {
    val maxNodes = 2 * maxCodeEntries - 1
    new ModuleManifest(
      "PredictiveEscapeTreeParser", 1,
      Vector(
        PortSchema("cfg", PredictiveEscapeTreeParseConfigDomain(
          maxFrameSamples, maxCodeEntries, maxCodeBits)),
        PortSchema("in", FormatByteDomain(1, "PEH1-tree-7-v1"))
      ),
      Vector(
        PortSchema("info", HuffmanTreeFrameInfoDomain(
          7, maxFrameSamples, maxNodes)),
        PortSchema("node", HuffmanDecodeNodeDomain(7, maxNodes))
      ),
      Frame, InternallyReserved, Structural, Some(maxNodes),
      Some("PredictiveEscapeTreeSerializer"),
      FormatBoundary("predictiveescapehuffman")
    )
  }

  private def payloadFormat(
      bits: Int,
      signed: Boolean,
      mode: String
  ): FormatByteDomain = FormatByteDomain(
    1,
    s"PEH1-$mode-payload-$bits-${if (signed) "signed" else "unsigned"}-v1"
  )

  def rawPayloadSerializer(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeRawPayloadSerializer", 1,
    Vector(
      PortSchema("cfg", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("in", DenseSideStoredFrameDomain(
        bits, 1, maxFrameSamples, 1,
        PredictiveEscapeStorage.metadataBits(maxFrameSamples)))
    ),
    Vector(PortSchema("out", payloadFormat(bits, signed, "raw"))),
    Frame, InternallyReserved, Exact,
    Some(maxFrameSamples * (bits / 8)),
    Some("PredictiveEscapeRawPayloadParser"),
    FormatBoundary("predictiveescapehuffman")
  )

  def rawPayloadParser(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeRawPayloadParser", 1,
    Vector(
      PortSchema("cfg", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("in", payloadFormat(bits, signed, "raw"))
    ),
    Vector(PortSchema("out", DenseSideStoredFrameDomain(
      bits, 1, maxFrameSamples, 1,
      PredictiveEscapeStorage.metadataBits(maxFrameSamples)))),
    Frame, InternallyReserved, Structural, Some(1),
    Some("PredictiveEscapeRawPayloadSerializer"),
    FormatBoundary("predictiveescapehuffman")
  )

  def fixedPayloadSerializer(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeFixedPayloadSerializer", 1,
    Vector(
      PortSchema("cfg", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("in", FixedWidthDenseSideStoredFrameDomain(
        7, bits, maxFrameSamples, maxFrameSamples,
        PredictiveEscapeStorage.metadataBits(maxFrameSamples)))
    ),
    Vector(PortSchema("out", payloadFormat(bits, signed, "fixed7"))),
    Frame, InternallyReserved, Exact,
    Some((maxFrameSamples * 7 + 7) / 8 +
      maxFrameSamples * (bits / 8)),
    Some("PredictiveEscapeFixedPayloadParser"),
    FormatBoundary("predictiveescapehuffman")
  )

  /**
    * Scheduled physical alternative to the retained fixed-width serializer.
    *
    * The PEH1 byte grammar is unchanged, but this implementation consumes the
    * canonical dense/side frame directly and replays it through addressed
    * storage and narrow reusable coding adapters. It is therefore a PEH1
    * format boundary, not a new generic primitive; the generic fixed-width
    * packer remains the semantic/reference composition above.
    */
  def fixedPayloadSerializerScheduled(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeFixedPayloadSerializerScheduled", 1,
    Vector(
      PortSchema("cfg", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("in", DenseSideStoredFrameDomain(
        7, bits, maxFrameSamples, maxFrameSamples,
        PredictiveEscapeStorage.metadataBits(maxFrameSamples)))
    ),
    Vector(PortSchema("out", payloadFormat(bits, signed, "fixed7"))),
    Frame, InternallyReserved, Exact,
    Some((maxFrameSamples * 7 + 7) / 8 +
      maxFrameSamples * (bits / 8)),
    Some("PredictiveEscapeFixedPayloadParserScheduled"),
    FormatBoundary("predictiveescapehuffman")
  )

  def fixedPayloadParserScheduled(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeFixedPayloadParserScheduled", 1,
    Vector(
      PortSchema("cfg", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("in", payloadFormat(bits, signed, "fixed7"))
    ),
    Vector(PortSchema("out", DenseSideStoredFrameDomain(
      7, bits, maxFrameSamples, maxFrameSamples,
      PredictiveEscapeStorage.metadataBits(maxFrameSamples)))),
    Frame, InternallyReserved, Structural, Some(1),
    Some("PredictiveEscapeFixedPayloadSerializerScheduled"),
    FormatBoundary("predictiveescapehuffman")
  )

  def fixedPayloadParser(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeFixedPayloadParser", 1,
    Vector(
      PortSchema("cfg", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("in", payloadFormat(bits, signed, "fixed7"))
    ),
    Vector(PortSchema("out", FixedWidthDenseSideStoredFrameDomain(
      7, bits, maxFrameSamples, maxFrameSamples,
      PredictiveEscapeStorage.metadataBits(maxFrameSamples)))),
    Frame, InternallyReserved, Structural, Some(1),
    Some("PredictiveEscapeFixedPayloadSerializer"),
    FormatBoundary("predictiveescapehuffman")
  )

  def huffmanPayloadSerializer(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeHuffmanPayloadSerializer", 1,
    Vector(
      PortSchema("cfg", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("frame", DenseSideStoredFrameDomain(
        7, bits, maxFrameSamples, maxFrameSamples,
        PredictiveEscapeStorage.metadataBits(maxFrameSamples))),
      PortSchema("analysis", PredictiveEscapeEntropyAnalysisDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits))
    ),
    Vector(PortSchema("out", payloadFormat(bits, signed, "huffman7"))),
    Frame, InternallyReserved, Exact,
    Some(3 * maxCodeEntries - 1 +
      (maxFrameSamples * maxCodeBits + 7) / 8 +
      maxFrameSamples * (bits / 8)),
    Some("PredictiveEscapeHuffmanPayloadParser"),
    FormatBoundary("predictiveescapehuffman")
  )

  def huffmanPayloadParser(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeHuffmanPayloadParser", 1,
    Vector(
      PortSchema("cfg", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("in", payloadFormat(bits, signed, "huffman7"))
    ),
    Vector(PortSchema("out", DenseSideStoredFrameDomain(
      7, bits, maxFrameSamples, maxFrameSamples,
      PredictiveEscapeStorage.metadataBits(maxFrameSamples)))),
    Frame, InternallyReserved, Structural, None,
    Some("PredictiveEscapeHuffmanPayloadSerializer"),
    FormatBoundary("predictiveescapehuffman")
  )

  private def fileFormat(
      bits: Int,
      signed: Boolean
  ): FormatByteDomain = FormatByteDomain(
    1,
    s"PEH1-file-$bits-${if (signed) "signed" else "unsigned"}-v1"
  )

  def fileAssembler(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = {
    val rawBytes = maxFrameSamples * (bits / 8)
    val fixedBytes = (maxFrameSamples * 7 + 7) / 8 + rawBytes
    val huffmanBytes = 3 * maxCodeEntries - 1 +
      (maxFrameSamples * maxCodeBits + 7) / 8 + rawBytes
    new ModuleManifest(
      "PredictiveEscapeFileAssembler", 1,
      Vector(
        PortSchema("header", headerDomain(
          bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
        PortSchema("raw", payloadFormat(bits, signed, "raw")),
        PortSchema("fixed", payloadFormat(bits, signed, "fixed7")),
        PortSchema("huffman", payloadFormat(bits, signed, "huffman7"))
      ),
      Vector(
        PortSchema("rawConfig", headerDomain(
          bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
        PortSchema("fixedConfig", headerDomain(
          bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
        PortSchema("huffmanConfig", headerDomain(
          bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
        PortSchema("out", fileFormat(bits, signed))
      ),
      Frame, InternallyReserved, Exact,
      Some(40 + Seq(rawBytes, fixedBytes, huffmanBytes).max),
      Some("PredictiveEscapeFileRouter"),
      FormatBoundary("predictiveescapehuffman")
    )
  }

  def fileRouter(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeFileRouter", 1,
    Vector(PortSchema("in", fileFormat(bits, signed))),
    Vector(
      PortSchema("rawConfig", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("fixedConfig", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("huffmanConfig", headerDomain(
        bits, signed, maxFrameSamples, maxCodeEntries, maxCodeBits)),
      PortSchema("raw", payloadFormat(bits, signed, "raw")),
      PortSchema("fixed", payloadFormat(bits, signed, "fixed7")),
      PortSchema("huffman", payloadFormat(bits, signed, "huffman7"))
    ),
    Frame, InternallyReserved, Structural, None,
    Some("PredictiveEscapeFileAssembler"),
    FormatBoundary("predictiveescapehuffman")
  )

  /** Complete bounded PEH1 compressor with exact raw/fixed/Huffman selection. */
  def compressor(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      outBytes: Int
  ): ModuleManifest = {
    val rawBytes = maxFrameSamples * (bits / 8)
    val fixedBytes = (maxFrameSamples * 7 + 7) / 8 + rawBytes
    val huffmanBytes = 3 * maxCodeEntries - 1 +
      (maxFrameSamples * maxCodeBits + 7) / 8 + rawBytes
    new ModuleManifest(
      "PredictiveEscapeHuffmanCompressor", 1,
      Vector(
        PortSchema("cfg", PredictiveEscapeCodecConfigDomain(
          bits, signed, maxFrameSamples)),
        PortSchema("in", SampleDomain(bits, 1, signed))
      ),
      Vector(PortSchema("out", FormatByteDomain(
        outBytes,
        s"PEH1-file-$bits-${if (signed) "signed" else "unsigned"}-v1"
      ))),
      Frame, InternallyReserved, AbsoluteErrorBound("E"),
      Some(40 + Seq(rawBytes, fixedBytes, huffmanBytes).max),
      Some("PredictiveEscapeHuffmanDecompressor"),
      PipelineRecipe("predictiveescapehuffman")
    )
  }

  /** Complete strict inverse of the bounded PEH1 frame format. */
  def decompressor(
      bits: Int,
      signed: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      inBytes: Int
  ): ModuleManifest = new ModuleManifest(
    "PredictiveEscapeHuffmanDecompressor", 1,
    Vector(PortSchema("in", FormatByteDomain(
      inBytes,
      s"PEH1-file-$bits-${if (signed) "signed" else "unsigned"}-v1"
    ))),
    Vector(PortSchema("out", SampleDomain(bits, 1, signed))),
    Frame, InternallyReserved, AbsoluteErrorBound("E"),
    Some(maxFrameSamples),
    Some("PredictiveEscapeHuffmanCompressor"),
    PipelineRecipe("predictiveescapehuffman")
  )
}
