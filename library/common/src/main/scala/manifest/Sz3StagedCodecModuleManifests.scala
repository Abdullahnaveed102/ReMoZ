/*
 * ReMoZ | manifest | Sz3StagedCodecModuleManifests
 *
 * Typed catalog entries for complete bounded SZ3 staged paths and adapters.
 * - Methods: positiveUInt32ToBinary64, positiveBinary64ToUInt32,
 *   fixedInt32LittleEndianSerializer.
 */

package modularhwcomp.manifest

/** Bounded count command for a scalar Int32 little-endian byte section. */
final case class FixedInt32ByteFrameConfigDomain(maxItems: Int)
    extends StreamDomain {
  require(maxItems >= 1)
}

/** Strictly positive integer domain used for an absolute-error bound. */
case object PositiveUInt32Domain extends StreamDomain

/** Exact IEEE-754 binary64 encoding of a positive integral UInt32 value. */
case object PositiveIntegralBinary64Domain extends StreamDomain

/** Command for the bounded signed-int32 SZ3 sample-to-staged recipe. */
final case class Sz3SampleToStagedConfigDomain(
    maxSamples: Int
) extends StreamDomain {
  require(maxSamples >= 2 && maxSamples <= 4096)
}

/** Count-before-byte information published by the staged SZ3 compressor. */
final case class Sz3StagedFrameInfoDomain(
    maxSamples: Int,
    maxStagedBytes: Int
) extends StreamDomain {
  require(maxSamples >= 1)
  require(maxStagedBytes >= 1)
}

/** Metadata validated before the inverse staged recipe releases samples. */
final case class Sz3DecodedStagedFrameInfoDomain(maxSamples: Int)
    extends StreamDomain {
  require(maxSamples >= 1)
}

/**
  * Typed catalog entries for complete bounded SZ3 staged paths and adapters.
  *
  * The integer/binary64 and little-endian conversions are generic primitives.
  * The two sample/staged compositions are pipeline recipes because they fix the
  * SZ3 traversal, entropy, metadata, and pre-Zstd byte ordering.
  */
object Sz3StagedCodecModuleManifests {
  import CorrectnessClass._
  import ReuseScope._
  import StallBehavior._
  import StateScope._

  def positiveUInt32ToBinary64: ModuleManifest = ModuleManifest(
    "PositiveUInt32ToBinary64",
    1,
    Vector(PortSchema("in", PositiveUInt32Domain)),
    Vector(PortSchema("out", PositiveIntegralBinary64Domain)),
    Stateless,
    FullyStallable,
    Exact,
    Some(1),
    Some("PositiveBinary64ToUInt32"),
    GenericPrimitive
  )

  def positiveBinary64ToUInt32: ModuleManifest = ModuleManifest(
    "PositiveBinary64ToUInt32",
    1,
    Vector(PortSchema("in", PositiveIntegralBinary64Domain)),
    Vector(PortSchema("out", PositiveUInt32Domain)),
    Stateless,
    FullyStallable,
    Exact,
    Some(1),
    Some("PositiveUInt32ToBinary64"),
    GenericPrimitive
  )

  def fixedInt32LittleEndianSerializer(
      maxItems: Int
  ): ModuleManifest = ModuleManifest(
    "FixedInt32LittleEndianSerializer",
    1,
    Vector(
      PortSchema("cfg", FixedInt32ByteFrameConfigDomain(maxItems)),
      PortSchema("in", CodeDomain(32, 1, "int32-bit-pattern"))
    ),
    Vector(PortSchema(
      "out", FormatByteDomain(1, "fixed-int32-little-endian")
    )),
    Frame,
    InternallyReserved,
    Exact,
    Some(4),
    Some("FixedInt32LittleEndianParser"),
    GenericPrimitive
  )

  def fixedInt32LittleEndianParser(
      maxItems: Int
  ): ModuleManifest = ModuleManifest(
    "FixedInt32LittleEndianParser",
    1,
    Vector(
      PortSchema("cfg", FixedInt32ByteFrameConfigDomain(maxItems)),
      PortSchema(
        "in", FormatByteDomain(1, "fixed-int32-little-endian")
      )
    ),
    Vector(PortSchema(
      "out", CodeDomain(32, 1, "int32-bit-pattern")
    )),
    Frame,
    InternallyReserved,
    Exact,
    Some(1),
    Some("FixedInt32LittleEndianSerializer"),
    GenericPrimitive
  )

  def sz3SampleToStagedCompressor(
      maxSamples: Int,
      maxStagedBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3SampleToStagedCompressor",
    2,
    Vector(
      PortSchema("cfg", Sz3SampleToStagedConfigDomain(maxSamples)),
      PortSchema("in", SampleDomain(32, 1, signed = true))
    ),
    Vector(
      PortSchema("info", Sz3StagedFrameInfoDomain(
        maxSamples, maxStagedBytes
      )),
      PortSchema(
        "out", FormatByteDomain(1, "sz3-staged-payload")
      )
    ),
    Frame,
    InternallyReserved,
    AbsoluteErrorBound(
      "abs(original - reconstructed) <= absErrorBound"
    ),
    None,
    Some("Sz3StagedToSampleDecompressor"),
    PipelineRecipe("sz3")
  )

  def sz3StagedToSampleDecompressor(
      maxSamples: Int,
      maxStagedBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3StagedToSampleDecompressor",
    2,
    Vector(
      PortSchema("cfg", Sz3StagedPayloadReadConfigDomain(
        maxStagedBytes
      )),
      PortSchema(
        "in", FormatByteDomain(1, "sz3-staged-payload")
      )
    ),
    Vector(
      PortSchema("info",
        Sz3DecodedStagedFrameInfoDomain(maxSamples)),
      PortSchema("out",
        SampleDomain(32, 1, signed = true))
    ),
    Frame,
    InternallyReserved,
    Exact,
    Some(1),
    Some("Sz3SampleToStagedCompressor"),
    PipelineRecipe("sz3")
  )
}
