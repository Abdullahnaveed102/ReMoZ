/*
 * ReMoZ | manifest | SparseMapModuleManifests
 *
 * Focused catalog for the first non-reference compressor composition.
 * - Methods: zeroBitmapCompactor, zeroBitmapSplitter, zeroBitmapJoiner.
 */

package modularhwcomp.manifest

/** Semantic block produced by the generic zero-bitmap split/join pair. */
final case class SparseMapBlockDomain(
    bits: Int,
    maxBlockSize: Int,
    signed: Boolean
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(bits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
}

/** Stable nonzero compaction with no codec-specific raw/sparse choice. */
final case class ZeroCompactedBlockDomain(
    bits: Int,
    maxBlockSize: Int,
    signed: Boolean
) extends StreamDomain {
  require(bits >= 1)
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
}

/** Validated metadata boundary recovered from the `SPM1` header. */
final case class SparseMapHeaderDomain(maxBlockSize: Int) extends StreamDomain {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
}

/**
  * Focused catalog for the first non-reference compressor composition.
  *
  * Explicit reuse scopes distinguish the generic bitmap transform from its
  * byte format and from the complete SparseMap recipe. This is the taxonomy a
  * later composition tool should see rather than treating every new class as
  * a codec-specific primitive.
  */
object SparseMapModuleManifests {
  import CorrectnessClass._
  import ReuseScope._
  import StallBehavior._
  import StateScope._

  private def typedFormat(prefix: String, bits: Int, signed: Boolean): String =
    s"$prefix-$bits-${if (signed) "signed" else "unsigned"}-v1"

  def zeroBitmapCompactor(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "ZeroBitmapCompactor", 1,
    Vector(PortSchema("in", SampleBlockDomain(bits, maxBlockSize, signed))),
    Vector(PortSchema("out", ZeroCompactedBlockDomain(
      bits, maxBlockSize, signed
    ))),
    Block, InternallyReserved, Exact, Some(1), None,
    GenericPrimitive
  )

  def zeroBitmapSplitter(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "ZeroBitmapSplitter", 1,
    Vector(PortSchema("in", SampleBlockDomain(bits, maxBlockSize, signed))),
    Vector(PortSchema("out", SparseMapBlockDomain(bits, maxBlockSize, signed))),
    Block, InternallyReserved, Exact, Some(1), None,
    GenericPrimitive
  )

  def zeroBitmapJoiner(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "ZeroBitmapJoiner", 1,
    Vector(PortSchema("in", SparseMapBlockDomain(bits, maxBlockSize, signed))),
    Vector(PortSchema("out", SampleBlockDomain(bits, maxBlockSize, signed))),
    Block, InternallyReserved, Exact, Some(1), None,
    GenericPrimitive
  )

  def headerSerializer(maxBlockSize: Int): ModuleManifest = new ModuleManifest(
    "SparseMapHeaderSerializer", 1, Vector.empty,
    Vector(PortSchema("out", FormatByteDomain(1, "SPM1-header-v1"))),
    Frame, InternallyReserved, Exact, Some(16), Some("SparseMapHeaderParser"),
    FormatBoundary("sparsemap")
  )

  def headerParser(maxBlockSize: Int): ModuleManifest = new ModuleManifest(
    "SparseMapHeaderParser", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "SPM1-header-v1"))),
    Vector(PortSchema("out", SparseMapHeaderDomain(maxBlockSize))),
    Frame, InternallyReserved, Structural, Some(1),
    Some("SparseMapHeaderSerializer"), FormatBoundary("sparsemap")
  )

  def blockSerializer(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "SparseMapBlockSerializer", 1,
    Vector(PortSchema("in", SparseMapBlockDomain(bits, maxBlockSize, signed))),
    Vector(PortSchema("out", FormatByteDomain(
      1, typedFormat("SPM1-block", bits, signed)
    ))),
    Block, InternallyReserved, Exact,
    Some(2 + maxBlockSize * (bits / 8)), Some("SparseMapBlockParser"),
    FormatBoundary("sparsemap")
  )

  def blockParser(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "SparseMapBlockParser", 1,
    Vector(PortSchema("in", FormatByteDomain(
      1, typedFormat("SPM1-block", bits, signed)
    ))),
    Vector(PortSchema("out", SparseMapBlockDomain(bits, maxBlockSize, signed))),
    Block, InternallyReserved, Exact, Some(1), Some("SparseMapBlockSerializer"),
    FormatBoundary("sparsemap")
  )

  def compressor(
      bits: Int,
      maxBlockSize: Int,
      outBytes: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "SparseMapSimpleIntCompressor", 1,
    Vector(PortSchema("in", SampleDomain(bits, 1, signed))),
    Vector(PortSchema("out", FormatByteDomain(
      outBytes, typedFormat("SPM1", bits, signed)
    ))),
    Frame, InternallyReserved, Exact,
    Some(2 + maxBlockSize * (bits / 8)),
    Some("SparseMapSimpleIntDecompressor"), PipelineRecipe("sparsemap")
  )

  def decompressor(
      bits: Int,
      maxBlockSize: Int,
      inBytes: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "SparseMapSimpleIntDecompressor", 1,
    Vector(PortSchema("in", FormatByteDomain(
      inBytes, typedFormat("SPM1", bits, signed)
    ))),
    Vector(PortSchema("out", SampleDomain(bits, 1, signed))),
    Frame, InternallyReserved, Exact, Some(maxBlockSize),
    Some("SparseMapSimpleIntCompressor"), PipelineRecipe("sparsemap")
  )
}
