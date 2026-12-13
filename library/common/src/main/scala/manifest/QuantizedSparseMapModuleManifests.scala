/*
 * ReMoZ | manifest | QuantizedSparseMapModuleManifests
 *
 * Semantic catalog for the implemented QSM1 protocol and format boundary.
 * - Methods: zeroAnchorQuantizer, zeroAnchorDequantizer, blockEncoder.
 */

package modularhwcomp.manifest

/** Frame-scoped absolute-error requirement for an unsigned integer domain. */
final case class AbsoluteErrorConfigDomain(bits: Int) extends StreamDomain {
  require(Seq(8, 16, 32).contains(bits))
}

/** Validated metadata recovered from the exact QSM1 header boundary. */
final case class QuantizedSparseMapHeaderDomain(maxBlockSize: Int)
    extends StreamDomain {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
}

/** Selected raw/dense/sparse QSM1 block before external byte layout. */
final case class QuantizedSparseMapBlockDomain(
    bits: Int,
    maxBlockSize: Int
) extends StreamDomain {
  require(Seq(8, 16, 32).contains(bits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
}

/** Semantic catalog for the implemented QSM1 protocol and format boundary. */
object QuantizedSparseMapModuleManifests {
  import CorrectnessClass._
  import ReuseScope._
  import StallBehavior._
  import StateScope._

  private def typedFormat(prefix: String, bits: Int): String =
    s"$prefix-$bits-unsigned-v1"

  private def typedHeader(bits: Int): String = {
    require(Seq(8, 16, 32).contains(bits))
    s"QSM1-header-$bits-unsigned-v1"
  }

  private def typedStream(bits: Int): String = {
    require(Seq(8, 16, 32).contains(bits))
    s"QSM1-$bits-unsigned-v1"
  }

  def zeroAnchorQuantizer(
      bits: Int,
      maxBlockSize: Int
  ): ModuleManifest = new ModuleManifest(
    "ZeroAnchorBlockQuantizer", 1,
    Vector(PortSchema("in", SampleBlockDomain(
      bits, maxBlockSize, signed = false
    ))),
    Vector(PortSchema("out", OffsetBlockDomain(
      bits, maxBlockSize, signedBase = false,
      meaning = "zero-anchor-absolute-error-index"
    ))),
    Frame, InternallyReserved, AbsoluteErrorBound("E"), Some(1),
    Some("ZeroAnchorBlockDequantizer"), GenericPrimitive
  )

  def zeroAnchorDequantizer(
      bits: Int,
      maxBlockSize: Int
  ): ModuleManifest = new ModuleManifest(
    "ZeroAnchorBlockDequantizer", 1,
    Vector(PortSchema("in", OffsetBlockDomain(
      bits, maxBlockSize, signedBase = false,
      meaning = "zero-anchor-absolute-error-index"
    ))),
    Vector(PortSchema("out", SampleBlockDomain(
      bits, maxBlockSize, signed = false
    ))),
    Frame, InternallyReserved, AbsoluteErrorBound("E"), Some(1),
    Some("ZeroAnchorBlockQuantizer"), GenericPrimitive
  )

  def blockEncoder(
      bits: Int,
      maxBlockSize: Int
  ): ModuleManifest = new ModuleManifest(
    "QuantizedSparseMapBlockEncoder", 1,
    Vector(PortSchema("in", SampleBlockDomain(
      bits, maxBlockSize, signed = false
    ))),
    Vector(PortSchema("out", QuantizedSparseMapBlockDomain(
      bits, maxBlockSize
    ))),
    Block, InternallyReserved, AbsoluteErrorBound("E"), Some(1),
    Some("QuantizedSparseMapBlockDecoder"),
    FamilyCore("quantizedsparsemap")
  )

  def blockDecoder(
      bits: Int,
      maxBlockSize: Int
  ): ModuleManifest = new ModuleManifest(
    "QuantizedSparseMapBlockDecoder", 1,
    Vector(PortSchema("in", QuantizedSparseMapBlockDomain(
      bits, maxBlockSize
    ))),
    Vector(PortSchema("out", SampleBlockDomain(
      bits, maxBlockSize, signed = false
    ))),
    Block, InternallyReserved, AbsoluteErrorBound("E"), Some(maxBlockSize),
    Some("QuantizedSparseMapBlockEncoder"),
    FamilyCore("quantizedsparsemap")
  )

  def headerSerializer(
      bits: Int,
      maxBlockSize: Int
  ): ModuleManifest = new ModuleManifest(
    "QuantizedSparseMapHeaderSerializer", 1, Vector.empty,
    Vector(PortSchema("out", FormatByteDomain(1, typedHeader(bits)))),
    Frame, InternallyReserved, Exact, Some(20),
    Some("QuantizedSparseMapHeaderParser"), FormatBoundary("qsm1")
  )

  def headerParser(
      bits: Int,
      maxBlockSize: Int
  ): ModuleManifest = new ModuleManifest(
    "QuantizedSparseMapHeaderParser", 1,
    Vector(PortSchema("in", FormatByteDomain(1, typedHeader(bits)))),
    Vector(PortSchema("out", QuantizedSparseMapHeaderDomain(maxBlockSize))),
    Frame, InternallyReserved, Structural, Some(1),
    Some("QuantizedSparseMapHeaderSerializer"), FormatBoundary("qsm1")
  )

  def blockSerializer(
      bits: Int,
      maxBlockSize: Int
  ): ModuleManifest = new ModuleManifest(
    "QuantizedSparseMapBlockSerializer", 1,
    Vector(PortSchema("in", QuantizedSparseMapBlockDomain(bits, maxBlockSize))),
    Vector(PortSchema("out", FormatByteDomain(
      1, typedFormat("QSM1-block", bits)
    ))),
    Block, InternallyReserved, Exact,
    Some(3 + (maxBlockSize + 7) / 8 +
      (maxBlockSize * bits + 7) / 8),
    Some("QuantizedSparseMapBlockParser"), FormatBoundary("qsm1")
  )

  def blockParser(
      bits: Int,
      maxBlockSize: Int
  ): ModuleManifest = new ModuleManifest(
    "QuantizedSparseMapBlockParser", 1,
    Vector(PortSchema("in", FormatByteDomain(
      1, typedFormat("QSM1-block", bits)
    ))),
    Vector(PortSchema("out", QuantizedSparseMapBlockDomain(bits, maxBlockSize))),
    Block, InternallyReserved, Exact, Some(1),
    Some("QuantizedSparseMapBlockSerializer"), FormatBoundary("qsm1")
  )

  def compressor(
      bits: Int,
      maxBlockSize: Int,
      outBytes: Int
  ): ModuleManifest = new ModuleManifest(
    "QuantizedSparseMapSimpleIntCompressor", 1,
    Vector(PortSchema("in", SampleDomain(bits, 1, signed = false))),
    Vector(PortSchema("out", FormatByteDomain(
      outBytes, typedStream(bits)
    ))),
    Frame, InternallyReserved, AbsoluteErrorBound("E"), Some(1),
    Some("QuantizedSparseMapSimpleIntDecompressor"),
    PipelineRecipe("quantizedsparsemap")
  )

  def decompressor(
      bits: Int,
      maxBlockSize: Int,
      inBytes: Int
  ): ModuleManifest = new ModuleManifest(
    "QuantizedSparseMapSimpleIntDecompressor", 1,
    Vector(PortSchema("in", FormatByteDomain(
      inBytes, typedStream(bits)
    ))),
    Vector(PortSchema("out", SampleDomain(bits, 1, signed = false))),
    Frame, InternallyReserved, AbsoluteErrorBound("E"), Some(maxBlockSize),
    Some("QuantizedSparseMapSimpleIntCompressor"),
    PipelineRecipe("quantizedsparsemap")
  )
}
