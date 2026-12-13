/*
 * ReMoZ | manifest | Sz3ExternalFileCodecModuleManifests
 *
 * Typed recipes for complete SZ3 sample/file paths with external Zstd ports.
 * - Methods: sz3SampleToExternalFileCompressor, sz3ExternalFileToSampleDecompressor.
 */

package modularhwcomp.manifest

/** Terminal response domain for an explicitly external Zstd transaction. */
final case class Sz3ExternalZstdCompletionDomain(
    maxStagedBytes: Int,
    maxCompressedBytes: Int
) extends StreamDomain {
  require(maxStagedBytes >= 1)
  require(maxCompressedBytes >= 1)
}

/**
  * Typed recipes for complete SZ3 sample/file paths with external Zstd ports.
  *
  * These recipes own all SZ3 bytes and validation but deliberately expose the
  * backend transaction. This permits software, vendor IP, or a future reusable
  * Zstd core to be substituted without changing the SZ3 module graph.
  */
object Sz3ExternalFileCodecModuleManifests {
  import CorrectnessClass._
  import ReuseScope._
  import StallBehavior._
  import StateScope._

  def sz3SampleToExternalFileCompressor(
      maxSamples: Int,
      maxStagedBytes: Int,
      maxCompressedBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3SampleToExternalFileCompressor",
    1,
    Vector(
      PortSchema("cfg", Sz3SampleToStagedConfigDomain(maxSamples)),
      PortSchema("in", SampleDomain(32, 1, signed = true)),
      PortSchema("zstdResponse", Sz3ExternalZstdCompletionDomain(
        maxStagedBytes, maxCompressedBytes
      )),
      PortSchema("zstdOutput",
        FormatByteDomain(1, "zstd-frame"))
    ),
    Vector(
      PortSchema("zstdRequest", Sz3StagedFrameInfoDomain(
        maxSamples, maxStagedBytes
      )),
      PortSchema("zstdInput",
        FormatByteDomain(1, "sz3-staged-payload")),
      PortSchema("zstdAbort", CodeDomain(16, 1, "frame-id")),
      PortSchema("out", FormatByteDomain(1, "sz3-file"))
    ),
    Frame,
    InternallyReserved,
    AbsoluteErrorBound(
      "abs(original - reconstructed) <= absErrorBound"
    ),
    None,
    Some("Sz3ExternalFileToSampleDecompressor"),
    PipelineRecipe("sz3")
  )

  def sz3ExternalFileToSampleDecompressor(
      maxSamples: Int,
      maxStagedBytes: Int,
      maxCompressedBytes: Int
  ): ModuleManifest = {
    val sampleBits = 32 - Integer.numberOfLeadingZeros(maxSamples)
    val maxConfigBytes = 32 + (sampleBits + 7) / 8
    val maxFileBytes =
      16 + 8 + maxCompressedBytes + maxConfigBytes
    ModuleManifest(
      "Sz3ExternalFileToSampleDecompressor",
      1,
      Vector(
        PortSchema("cfg", Sz3FileReadConfigDomain(maxFileBytes)),
        PortSchema("in", FormatByteDomain(1, "sz3-file")),
        PortSchema("zstdResponse", Sz3ExternalZstdCompletionDomain(
          maxStagedBytes, maxCompressedBytes
        )),
        PortSchema("zstdOutput",
          FormatByteDomain(1, "sz3-staged-payload"))
      ),
      Vector(
        PortSchema("zstdRequest", Sz3ExternalZstdDescriptorDomain(
          maxStagedBytes, maxCompressedBytes
        )),
        PortSchema("zstdInput",
          FormatByteDomain(1, "zstd-frame")),
        PortSchema("zstdAbort", CodeDomain(16, 1, "frame-id")),
        PortSchema("out", SampleDomain(32, 1, signed = true))
      ),
      Frame,
      InternallyReserved,
      Exact,
      Some(1),
      Some("Sz3SampleToExternalFileCompressor"),
      PipelineRecipe("sz3")
    )
  }
}
