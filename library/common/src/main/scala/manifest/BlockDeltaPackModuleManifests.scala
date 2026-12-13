/*
 * ReMoZ | manifest | BlockDeltaPackModuleManifests
 *
 * Composition contracts for the restartable block-delta codec.
 * - Methods: deltaEncoder, deltaDecoder, fixedWidthPacker.
 */

package modularhwcomp.manifest

/** Validated metadata boundary recovered from the `BDP1` frame header. */
final case class BlockDeltaPackHeaderDomain(maxBlockSize: Int) extends StreamDomain {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
}

/**
  * Composition contracts for the restartable block-delta codec.
  *
  * Delta/ZigZag and fixed-width packing remain generic primitives. Only the
  * self-describing byte boundary and complete wiring recipe are codec-specific,
  * making the reusable/format/pipeline distinction explicit for later module
  * selection instead of inferring it from class names.
  */
object BlockDeltaPackModuleManifests {
  import CorrectnessClass._
  import ReuseScope._
  import StallBehavior._
  import StateScope._

  private val Meaning = "block-delta-zigzag"

  private def typedFormat(prefix: String, bits: Int, signed: Boolean): String =
    s"$prefix-$bits-${if (signed) "signed" else "unsigned"}-v1"

  def deltaEncoder(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "BlockDeltaZigZagEncoder", 1,
    Vector(PortSchema("in", SampleBlockDomain(bits, maxBlockSize, signed))),
    Vector(PortSchema("out", OffsetBlockDomain(
      bits + 1, maxBlockSize, signed, Meaning
    ))),
    Block, InternallyReserved, Exact, Some(1),
    Some("BlockDeltaZigZagDecoder"), GenericPrimitive
  )

  def deltaDecoder(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "BlockDeltaZigZagDecoder", 1,
    Vector(PortSchema("in", OffsetBlockDomain(
      bits + 1, maxBlockSize, signed, Meaning
    ))),
    Vector(PortSchema("out", SampleBlockDomain(bits, maxBlockSize, signed))),
    Block, InternallyReserved, Exact, Some(1),
    Some("BlockDeltaZigZagEncoder"), GenericPrimitive
  )

  def fixedWidthPacker(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = ImplementedModuleManifests.fixedWidthBlockPacker(
    bits + 1, maxBlockSize, signed, Meaning)

  def fixedWidthUnpacker(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = ImplementedModuleManifests.fixedWidthBlockUnpacker(
    bits + 1, maxBlockSize, signed, Meaning)

  def headerSerializer(maxBlockSize: Int): ModuleManifest = new ModuleManifest(
    "BlockDeltaPackHeaderSerializer", 1, Vector.empty,
    Vector(PortSchema("out", FormatByteDomain(1, "BDP1-header-v1"))),
    Frame, InternallyReserved, Exact, Some(16),
    Some("BlockDeltaPackHeaderParser"), FormatBoundary("blockdeltapack")
  )

  def headerParser(maxBlockSize: Int): ModuleManifest = new ModuleManifest(
    "BlockDeltaPackHeaderParser", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "BDP1-header-v1"))),
    Vector(PortSchema("out", BlockDeltaPackHeaderDomain(maxBlockSize))),
    Frame, InternallyReserved, Structural, Some(1),
    Some("BlockDeltaPackHeaderSerializer"), FormatBoundary("blockdeltapack")
  )

  def blockSerializer(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "BlockDeltaPackBlockSerializer", 1,
    Vector(PortSchema("in", PackedBlockDomain(
      bits + 1, maxBlockSize, signed, Meaning
    ))),
    Vector(PortSchema("out", FormatByteDomain(
      1, typedFormat("BDP1-block", bits, signed)
    ))),
    Block, InternallyReserved, Exact,
    Some(2 + bits / 8 + ((maxBlockSize * (bits + 1) + 7) / 8)),
    Some("BlockDeltaPackBlockParser"), FormatBoundary("blockdeltapack")
  )

  /** Selected low-area boundary that serializes offsets without a wide payload. */
  def streamingBlockSerializer(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "BlockDeltaPackOffsetBlockSerializer", 1,
    Vector(PortSchema("in", OffsetBlockDomain(
      bits + 1, maxBlockSize, signed, Meaning
    ))),
    Vector(PortSchema("out", FormatByteDomain(
      1, typedFormat("BDP1-block", bits, signed)
    ))),
    Block, InternallyReserved, Exact,
    Some(2 + bits / 8 + ((maxBlockSize * (bits + 1) + 7) / 8)),
    Some("BlockDeltaPackBlockParser"), FormatBoundary("blockdeltapack")
  )

  def blockParser(
      bits: Int,
      maxBlockSize: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "BlockDeltaPackBlockParser", 1,
    Vector(PortSchema("in", FormatByteDomain(
      1, typedFormat("BDP1-block", bits, signed)
    ))),
    Vector(PortSchema("out", PackedBlockDomain(
      bits + 1, maxBlockSize, signed, Meaning
    ))),
    Block, InternallyReserved, Exact, Some(1),
    Some("BlockDeltaPackBlockSerializer"), FormatBoundary("blockdeltapack")
  )

  def compressor(
      bits: Int,
      maxBlockSize: Int,
      outBytes: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "BlockDeltaPackCompressor", 1,
    Vector(PortSchema("in", SampleDomain(bits, 1, signed))),
    Vector(PortSchema("out", FormatByteDomain(
      outBytes, typedFormat("BDP1", bits, signed)
    ))),
    Frame, InternallyReserved, Exact,
    Some(2 + bits / 8 + ((maxBlockSize * (bits + 1) + 7) / 8)),
    Some("BlockDeltaPackDecompressor"), PipelineRecipe("blockdeltapack")
  )

  def decompressor(
      bits: Int,
      maxBlockSize: Int,
      inBytes: Int,
      signed: Boolean
  ): ModuleManifest = new ModuleManifest(
    "BlockDeltaPackDecompressor", 1,
    Vector(PortSchema("in", FormatByteDomain(
      inBytes, typedFormat("BDP1", bits, signed)
    ))),
    Vector(PortSchema("out", SampleDomain(bits, 1, signed))),
    Frame, InternallyReserved, Exact, Some(maxBlockSize),
    Some("BlockDeltaPackCompressor"), PipelineRecipe("blockdeltapack")
  )
}
