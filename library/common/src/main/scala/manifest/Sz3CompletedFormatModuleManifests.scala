/*
 * ReMoZ | manifest | Sz3CompletedFormatModuleManifests
 *
 * Manifests for the completed inverse and composed SZ3 format boundaries.
 * - Methods: sz3StagedPayloadSplitter, sz3SavedConfigSerializer, sz3SavedConfigParser.
 */

package modularhwcomp.manifest

/** Decode-side length context for a bounded SZ3 staged payload. */
final case class Sz3StagedPayloadReadConfigDomain(maxStagedBytes: Int)
    extends StreamDomain {
  require(maxStagedBytes >= 1)
}

/** Parsed/serializable project-local one-dimensional SZ3 configuration. */
final case class Sz3SavedConfig1DDomain(maxSamples: Int)
    extends StreamDomain {
  require(maxSamples >= 1)
}

/** Expected byte extent for one trailing SZ3 saved configuration. */
final case class Sz3SavedConfigReadConfigDomain(maxConfigBytes: Int)
    extends StreamDomain {
  require(maxConfigBytes >= 33)
}

/**
  * Manifests for the completed inverse and composed SZ3 format boundaries.
  *
  * These entries stay separate from compressor-family arithmetic: they own
  * exact SZ3 byte layout, while Zstd remains an external opaque-frame domain.
  */
object Sz3CompletedFormatModuleManifests {
  import CorrectnessClass._
  import ReuseScope._
  import StallBehavior._
  import StateScope._

  def sz3StagedPayloadSplitter(
      maxSamples: Int,
      maxTreeBytes: Int,
      maxEntropyBytes: Int,
      maxStagedBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3StagedPayloadSplitter",
    1,
    Vector(
      PortSchema("cfg", Sz3StagedPayloadReadConfigDomain(maxStagedBytes)),
      PortSchema("in", FormatByteDomain(1, "sz3-staged-payload"))
    ),
    Vector(
      PortSchema("descriptor", Sz3StagedPayloadDescriptorDomain(
        maxSamples, maxTreeBytes, maxEntropyBytes
      )),
      PortSchema("unpredictable", FormatByteDomain(
        1, "sz3-unpredictable-int32"
      )),
      PortSchema("tree", FormatByteDomain(1, "sz3-huffman-tree")),
      PortSchema("entropy", ByteDomain(1))
    ),
    Frame,
    InternallyReserved,
    Exact,
    Some(4),
    Some("Sz3StagedPayloadAssembler"),
    FormatBoundary("sz3")
  )

  def sz3SavedConfigSerializer(maxSamples: Int): ModuleManifest =
    ModuleManifest(
      "Sz3SavedConfigSerializer",
      1,
      Vector(PortSchema("in", Sz3SavedConfig1DDomain(maxSamples))),
      Vector(PortSchema(
        "out", FormatByteDomain(1, "sz3-saved-config")
      )),
      Frame,
      InternallyReserved,
      Exact,
      None,
      Some("Sz3SavedConfigParser"),
      FormatBoundary("sz3")
    )

  def sz3SavedConfigParser(
      maxSamples: Int,
      maxConfigBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3SavedConfigParser",
    1,
    Vector(
      PortSchema("cfg", Sz3SavedConfigReadConfigDomain(maxConfigBytes)),
      PortSchema("in", FormatByteDomain(1, "sz3-saved-config"))
    ),
    Vector(PortSchema("out", Sz3SavedConfig1DDomain(maxSamples))),
    Frame,
    InternallyReserved,
    Exact,
    Some(1),
    Some("Sz3SavedConfigSerializer"),
    FormatBoundary("sz3")
  )

  def sz3PreZstdPayloadWriter(
      maxSamples: Int,
      maxCodeEntries: Int,
      maxEntropyBytes: Int
  ): ModuleManifest = {
    val maxTreeBytes = 13 + 7 * (2 * maxCodeEntries - 1)
    ModuleManifest(
      "Sz3PreZstdPayloadWriter",
      1,
      Vector(
        PortSchema("cfg", Sz3StagedPayloadDescriptorDomain(
          maxSamples, maxTreeBytes, maxEntropyBytes
        )),
        PortSchema("tree", Sz3HuffmanTreeMetadataDomain(
          maxSamples, maxCodeEntries
        )),
        PortSchema("unpredictable", FormatByteDomain(
          1, "sz3-unpredictable-int32"
        )),
        PortSchema("entropy", ByteDomain(1))
      ),
      Vector(PortSchema(
        "out", FormatByteDomain(1, "sz3-staged-payload")
      )),
      Frame,
      InternallyReserved,
      Exact,
      None,
      Some("Sz3PreZstdPayloadReader"),
      FormatBoundary("sz3")
    )
  }

  def sz3PreZstdPayloadReader(
      maxSamples: Int,
      maxCodeEntries: Int,
      maxEntropyBytes: Int,
      maxStagedBytes: Int
  ): ModuleManifest = {
    val maxTreeBytes = 13 + 7 * (2 * maxCodeEntries - 1)
    ModuleManifest(
      "Sz3PreZstdPayloadReader",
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
        PortSchema("tree", Sz3HuffmanTreeMetadataDomain(
          maxSamples, maxCodeEntries
        )),
        PortSchema("entropy", ByteDomain(1))
      ),
      Frame,
      InternallyReserved,
      Exact,
      Some(4),
      Some("Sz3PreZstdPayloadWriter"),
      FormatBoundary("sz3")
    )
  }

  def sz3ExternalFileWriter(
      maxSamples: Int,
      maxStagedBytes: Int,
      maxCompressedBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3ExternalFileWriter",
    1,
    Vector(
      PortSchema("zstd", Sz3ExternalZstdDescriptorDomain(
        maxStagedBytes, maxCompressedBytes
      )),
      PortSchema("savedConfig", Sz3SavedConfig1DDomain(maxSamples)),
      PortSchema("compressed", FormatByteDomain(1, "zstd-frame"))
    ),
    Vector(PortSchema("out", FormatByteDomain(1, "sz3-file"))),
    Frame,
    InternallyReserved,
    Exact,
    None,
    Some("Sz3ExternalFileReader"),
    FormatBoundary("sz3")
  )

  def sz3ExternalFileReader(
      maxSamples: Int,
      maxStagedBytes: Int,
      maxCompressedBytes: Int
  ): ModuleManifest = {
    val sampleBits = 32 - Integer.numberOfLeadingZeros(maxSamples)
    val configBytes = 32 + (sampleBits + 7) / 8
    val fileBytes = 16 + 8 + maxCompressedBytes + configBytes
    ModuleManifest(
      "Sz3ExternalFileReader",
      1,
      Vector(
        PortSchema("cfg", Sz3FileReadConfigDomain(fileBytes)),
        PortSchema("in", FormatByteDomain(1, "sz3-file"))
      ),
      Vector(
        PortSchema("zstd", Sz3ExternalZstdDescriptorDomain(
          maxStagedBytes, maxCompressedBytes
        )),
        PortSchema("compressed", FormatByteDomain(1, "zstd-frame")),
        PortSchema("savedConfig", Sz3SavedConfig1DDomain(maxSamples))
      ),
      Frame,
      InternallyReserved,
      Exact,
      Some(3),
      Some("Sz3ExternalFileWriter"),
      FormatBoundary("sz3")
    )
  }
}
