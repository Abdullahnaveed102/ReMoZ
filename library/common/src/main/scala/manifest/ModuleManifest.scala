/*
 * ReMoZ | manifest | ModuleManifest
 *
 * Elaboration-time description of a reusable hardware module.
 * - Methods: id, infer, connect.
 */

package modularhwcomp.manifest

/**
  * Semantic stream types used by the elaboration-time composition checker.
  * The trait is intentionally extensible so focused manifest files can add
  * domains without growing one monolithic catalog source.
  */
trait StreamDomain
final case class ByteDomain(bytesPerBeat: Int) extends StreamDomain {
  require(bytesPerBeat >= 1)
}
final case class FormatByteDomain(bytesPerBeat: Int, format: String) extends StreamDomain {
  require(bytesPerBeat >= 1 && format.nonEmpty)
}
final case class SampleDomain(bits: Int, lanes: Int, signed: Boolean) extends StreamDomain {
  require(bits >= 1 && lanes >= 1)
}
final case class CodeDomain(bits: Int, lanes: Int, meaning: String) extends StreamDomain {
  require(bits >= 1 && lanes >= 1 && meaning.nonEmpty)
}
final case class UnsignedDivisionRequestDomain(bits: Int) extends StreamDomain {
  require(bits >= 2 && bits <= 64)
}
final case class UnsignedDivisionResultDomain(bits: Int) extends StreamDomain {
  require(bits >= 2 && bits <= 64)
}
final case class BlockSampleDomain(bits: Int, maxBlockSize: Int, signed: Boolean)
    extends StreamDomain {
  require(bits >= 1 && maxBlockSize >= 1)
}
final case class SampleBlockDomain(bits: Int, maxBlockSize: Int, signed: Boolean)
    extends StreamDomain {
  require(bits >= 1 && maxBlockSize >= 1)
}
final case class MinMaxBlockDomain(bits: Int, maxBlockSize: Int, signed: Boolean)
    extends StreamDomain {
  require(bits >= 1 && maxBlockSize >= 1)
}
final case class AnalyzedBlockDomain(bits: Int, maxBlockSize: Int, signed: Boolean)
    extends StreamDomain {
  require(bits >= 1 && maxBlockSize >= 1)
}
final case class OffsetBlockDomain(
    bits: Int,
    maxBlockSize: Int,
    signedBase: Boolean,
    meaning: String = "exact-minimum-offset"
) extends StreamDomain {
  require(bits >= 1 && maxBlockSize >= 1 && meaning.nonEmpty)
}
final case class PackedBlockDomain(
    bits: Int,
    maxBlockSize: Int,
    signedBase: Boolean,
    meaning: String = "exact-minimum-offset"
) extends StreamDomain {
  require(bits >= 1 && maxBlockSize >= 1 && meaning.nonEmpty)
}
case object ZfpInt32SpatialBlockDomain extends StreamDomain
case object ZfpInt32LiftedBlockDomain extends StreamDomain
case object ZfpInt32MappedBlockDomain extends StreamDomain
case object ZfpInt32PrecisionBlockDomain extends StreamDomain
case object ZfpInt32PrefixedBlockDomain extends StreamDomain
case object ZfpInt32EmbeddedBlockDomain extends StreamDomain
case object ZfpInt32EmbeddedStreamConfigDomain extends StreamDomain
case object ZfpInt32DecodedHeaderDomain extends StreamDomain
case object ZfpInt32FileReadCommandDomain extends StreamDomain
case object Sz3PredictionSampleDomain extends StreamDomain
case object Sz3QuantizedSampleDomain extends StreamDomain
case object Sz3RecoverySampleDomain extends StreamDomain
case object Sz3QuantizationIndexDomain extends StreamDomain
case object Sz3UnpredictableValueDomain extends StreamDomain
case object Sz3ReconstructedFeedbackDomain extends StreamDomain
final case class EntropySymbolDomain(symbolBits: Int) extends StreamDomain {
  require(symbolBits >= 1)
}
case object EntropyBitDomain extends StreamDomain
final case class SymbolHistogramConfigDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxAlphabetSize: Int
) extends StreamDomain {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxAlphabetSize >= 1)
}
final case class SymbolHistogramRecordDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxAlphabetSize: Int
) extends StreamDomain {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxAlphabetSize >= 1)
}
final case class SparseSymbolHistogramConfigDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxEntries: Int
) extends StreamDomain {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxEntries >= 1)
}
final case class SparseSymbolHistogramSummaryDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxEntries: Int
) extends StreamDomain {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxEntries >= 1)
}
final case class SparseSymbolHistogramRecordDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxEntries: Int
) extends StreamDomain {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxEntries >= 1)
}

final case class HuffmanCodebookDomain(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(maxCodeBits >= 1)
}
final case class HuffmanCodebookLoadConfigDomain(
    maxFrameSymbols: Int,
    maxCodeEntries: Int
) extends StreamDomain {
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
}
final case class HuffmanCodebookEntryDomain(
    symbolBits: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends StreamDomain {
  require(symbolBits >= 1)
  require(maxCodeEntries >= 1 && BigInt(maxCodeEntries) <= (BigInt(1) << symbolBits))
  require(maxCodeBits >= 1)
}
final case class DenseSideDenseDomain(dataBits: Int) extends StreamDomain {
  require(dataBits >= 1)
}
final case class DenseSideValueDomain(dataBits: Int) extends StreamDomain {
  require(dataBits >= 1)
}
final case class DenseSideStoredFrameDomain(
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
final case class DenseSideMetadataDomain(
    maxDenseItems: Int,
    maxSideItems: Int,
    metadataBits: Int
) extends StreamDomain {
  require(maxDenseItems >= 1)
  require(maxSideItems >= 1 && maxSideItems <= maxDenseItems)
  require(metadataBits >= 1)
}
final case class Sz3DenseSideFrameMetadataDomain(maxSamples: Int) extends StreamDomain {
  require(maxSamples >= 2 && maxSamples <= 4096)
}
final case class Sz3InterpolationVisitDomain(maxSamples: Int) extends StreamDomain {
  require(maxSamples >= 2 && maxSamples <= 4096)
}
final case class Sz3InterpolationOperandsDomain(maxSamples: Int) extends StreamDomain {
  require(maxSamples >= 2 && maxSamples <= 4096)
}
final case class Sz3ReconstructedWriteDomain(maxSamples: Int) extends StreamDomain {
  require(maxSamples >= 2 && maxSamples <= 4096)
}
final case class LsbBitFieldDomain(maxBits: Int) extends StreamDomain {
  require(maxBits >= 1)
}
final case class LsbBitWordDomain(wordBits: Int) extends StreamDomain {
  require(wordBits >= 1)
}
final case class LsbBitReadRequestDomain(maxBits: Int) extends StreamDomain {
  require(maxBits >= 1)
}
final case class LsbBitReadResponseDomain(maxBits: Int) extends StreamDomain {
  require(maxBits >= 1)
}
final case class SzxHeaderDomain(maxBlockSize: Int) extends StreamDomain {
  require(maxBlockSize >= 1)
}
final case class StreamVByteHeaderDomain(valueBits: Int) extends StreamDomain {
  require(Seq(16, 32).contains(valueBits))
}
final case class StreamVByteClassifiedGroupDomain(valueBits: Int) extends StreamDomain {
  require(Seq(16, 32).contains(valueBits))
}
final case class StreamVByteKeyedGroupDomain(valueBits: Int) extends StreamDomain {
  require(Seq(16, 32).contains(valueBits))
}
final case class StreamVByteEncodedGroupDomain(valueBits: Int) extends StreamDomain {
  require(Seq(16, 32).contains(valueBits))
}
final case class StreamVByteDataGroupDomain(valueBits: Int) extends StreamDomain {
  require(Seq(16, 32).contains(valueBits))
}
final case class StreamVByteKeyGroupDomain(valueBits: Int) extends StreamDomain {
  require(Seq(16, 32).contains(valueBits))
}
final case class StreamVByteDecodedControlDomain(valueBits: Int) extends StreamDomain {
  require(Seq(16, 32).contains(valueBits))
}

final case class SzpHeaderDomain(valueBits: Int, maxBlockSize: Int) extends StreamDomain {
  require(Seq(16, 32).contains(valueBits) && maxBlockSize >= 1)
}
case object SzpSignMagnitudeBeatDomain extends StreamDomain
final case class SzpSignMagnitudeBlockDomain(maxBlockSize: Int) extends StreamDomain {
  require(maxBlockSize >= 1)
}
final case class SzpAnalyzedBlockDomain(maxBlockSize: Int) extends StreamDomain {
  require(maxBlockSize >= 1)
}
final case class SzpSignedBlockDomain(maxBlockSize: Int) extends StreamDomain {
  require(maxBlockSize >= 1)
}
final case class SzpPackedBlockDomain(maxBlockSize: Int) extends StreamDomain {
  require(maxBlockSize >= 1)
}
final case class LzTokenDomain(maxLiteralBytes: Int) extends StreamDomain {
  require(maxLiteralBytes >= 1)
}
final case class Lz4SequenceDomain(maxLiteralBytes: Int) extends StreamDomain {
  require(maxLiteralBytes >= 1)
}
case object Lz4DecodedHeaderDomain extends StreamDomain
final case class SnappyRecordDomain(maxLiteralBytes: Int) extends StreamDomain {
  require(maxLiteralBytes >= 1)
}
case object IntCodecDecodedHeaderDomain extends StreamDomain
case object SnappyRawHeaderDomain extends StreamDomain
case object LzWindowDomain extends StreamDomain
case object LzCandidateDomain extends StreamDomain
case object LzProbeDomain extends StreamDomain
case object LzCompareDomain extends StreamDomain
case object LzMatchDecisionDomain extends StreamDomain
case object LzSequenceDecisionDomain extends StreamDomain
/** Architectural reuse scope recorded for catalog and generator decisions. */
sealed trait ReuseScope {
  def id: String
}
object ReuseScope {
  case object GenericPrimitive extends ReuseScope {
    override val id: String = "generic"
  }
  final case class FamilyCore(family: String) extends ReuseScope {
    require(family.nonEmpty && family == family.toLowerCase)
    override val id: String = s"family:$family"
  }
  final case class FormatBoundary(format: String) extends ReuseScope {
    require(format.nonEmpty && format == format.toLowerCase)
    override val id: String = s"format:$format"
  }
  final case class PipelineRecipe(codec: String) extends ReuseScope {
    require(codec.nonEmpty && codec == codec.toLowerCase)
    override val id: String = s"pipeline:$codec"
  }

  private val pipelineByName: Map[String, String] = Map(
    "DeltaVarIntCompressor" -> "deltavarint",
    "DeltaVarIntDecompressor" -> "deltavarint",
    "Lz4SimpleIntCompressor" -> "lz4",
    "Lz4SimpleIntDecompressor" -> "lz4",
    "SnappySimpleIntCompressor" -> "snappy",
    "SnappySimpleIntDecompressor" -> "snappy",
    "StreamVByteSimpleIntCompressor" -> "streamvbyte",
    "StreamVByteSimpleIntDecompressor" -> "streamvbyte",
    "Sz3TraversalCompressor" -> "sz3",
    "Sz3TraversalDecompressor" -> "sz3",
    "SzpSimpleIntCompressor" -> "szp",
    "SzpSimpleIntDecompressor" -> "szp",
    "SzxSimpleIntCompressor" -> "szx",
    "SzxSimpleIntDecompressor" -> "szx",
    "QuantizedSparseMapSimpleIntCompressor" -> "quantizedsparsemap",
    "QuantizedSparseMapSimpleIntDecompressor" -> "quantizedsparsemap",
    "ZfpSimpleIntCompressor" -> "zfp",
    "ZfpSimpleIntDecompressor" -> "zfp"
  )

  private val formatByName: Map[String, String] = Map(
    "IntCodecContainerWriter" -> "common",
    "IntCodecContainerReader" -> "common",
    "Lz4TokenSequenceAdapter" -> "lz4",
    "Lz4SequenceTokenExpander" -> "lz4",
    "Lz4BlockSerializer" -> "lz4",
    "Lz4BlockParser" -> "lz4",
    "Lz4BlockTokenParser" -> "lz4",
    "Lz4ContainerWriter" -> "lz4",
    "Lz4ContainerReader" -> "lz4",
    "SnappyTokenRecordAdapter" -> "snappy",
    "SnappyRecordTokenExpander" -> "snappy",
    "SnappyRawSerializer" -> "snappy",
    "SnappyRawParser" -> "snappy",
    "SnappyRawTokenParser" -> "snappy",
    "SnappyContainerWriter" -> "snappy",
    "SnappyContainerReader" -> "snappy",
    "StreamVByteHeaderSerializer" -> "streamvbyte",
    "StreamVByteHeaderParser" -> "streamvbyte",
    "StreamVByteLayoutWriter" -> "streamvbyte",
    "StreamVByteLayoutReader" -> "streamvbyte",
    "SzpHeaderSerializer" -> "szp",
    "SzpHeaderParser" -> "szp",
    "SzpBlockSerializer" -> "szp",
    "SzpBlockParser" -> "szp",
    "SzxHeaderSerializer" -> "szx",
    "SzxHeaderParser" -> "szx",
    "SzxBlockSerializer" -> "szx",
    "SzxBlockParser" -> "szx",
    "QuantizedSparseMapHeaderSerializer" -> "qsm1",
    "QuantizedSparseMapHeaderParser" -> "qsm1",
    "QuantizedSparseMapBlockSerializer" -> "qsm1",
    "QuantizedSparseMapBlockParser" -> "qsm1"
  )

  /** Naming-policy fallback used by the source-compatible manifest factory. */
  def infer(moduleName: String): ReuseScope =
    pipelineByName.get(moduleName).map(PipelineRecipe).orElse(
      formatByName.get(moduleName).map(FormatBoundary)
    ).getOrElse {
      if (moduleName.startsWith("StreamVByte")) FamilyCore("streamvbyte")
      else if (moduleName.startsWith("Sz3")) FamilyCore("sz3")
      else if (moduleName.startsWith("Szp")) FamilyCore("szp")
      else if (moduleName.startsWith("Zfp")) FamilyCore("zfp")
      else if (moduleName.startsWith("Lz")) FamilyCore("lz")
      else if (moduleName.startsWith("QuantizedSparseMap"))
        FamilyCore("quantizedsparsemap")
      else GenericPrimitive
    }
}

/** Storage lifetime visible at a module boundary. */
sealed trait StateScope
object StateScope {
  case object Stateless extends StateScope
  case object Beat extends StateScope
  case object Block extends StateScope
  case object Frame extends StateScope
  case object HistoryWindow extends StateScope
}

/** Whether backpressure can stop every internal stage immediately. */
sealed trait StallBehavior
object StallBehavior {
  case object FullyStallable extends StallBehavior
  case object InternallyReserved extends StallBehavior
}

/** Reconstruction guarantee associated with a module or composed codec. */
sealed trait CorrectnessClass
object CorrectnessClass {
  case object Exact extends CorrectnessClass
  case object Structural extends CorrectnessClass
  final case class AbsoluteErrorBound(expression: String) extends CorrectnessClass {
    require(expression.nonEmpty)
  }
}

final case class PortSchema(name: String, domain: StreamDomain) {
  require(name.nonEmpty)
}

/**
  * Elaboration-time description of a reusable hardware module.
  *
  * This data never becomes a wide RTL bundle. It allows a future generator to
  * reject semantically invalid graphs before Chisel wiring begins and records
  * the state, stall, rate, and inverse assumptions needed by composition.
  */
final case class ModuleManifest(
    name: String,
    version: Int,
    inputs: Vector[PortSchema],
    outputs: Vector[PortSchema],
    stateScope: StateScope,
    stallBehavior: StallBehavior,
    correctness: CorrectnessClass,
    maxOutputPerInput: Option[Int],
    inverse: Option[String],
    reuseScope: ReuseScope
) {
  require(name.nonEmpty, "manifest name cannot be empty")
  require(version >= 1, "manifest version must be positive")
  require(inputs.map(_.name).distinct.size == inputs.size, "input port names must be unique")
  require(outputs.map(_.name).distinct.size == outputs.size, "output port names must be unique")
  maxOutputPerInput.foreach(bound => require(bound >= 0, "output bound cannot be negative"))
}

object ModuleManifest {
  /**
    * Source-compatible constructor that classifies existing catalog entries by
    * the documented module naming policy. New exceptions can pass an explicit
    * tenth argument instead.
    */
  def apply(
      name: String,
      version: Int,
      inputs: Vector[PortSchema],
      outputs: Vector[PortSchema],
      stateScope: StateScope,
      stallBehavior: StallBehavior,
      correctness: CorrectnessClass,
      maxOutputPerInput: Option[Int],
      inverse: Option[String]
  ): ModuleManifest = new ModuleManifest(
    name,
    version,
    inputs,
    outputs,
    stateScope,
    stallBehavior,
    correctness,
    maxOutputPerInput,
    inverse,
    ReuseScope.infer(name)
  )
}

/** Exact semantic compatibility check used before connecting two graph ports. */
object CompositionRules {
  def connect(
      producer: ModuleManifest,
      outputName: String,
      consumer: ModuleManifest,
      inputName: String
  ): Either[String, Unit] = {
    val output = producer.outputs.find(_.name == outputName)
    val input  = consumer.inputs.find(_.name == inputName)

    (output, input) match {
      case (None, _) => Left(s"${producer.name} has no output named $outputName")
      case (_, None) => Left(s"${consumer.name} has no input named $inputName")
      case (Some(out), Some(in)) if out.domain != in.domain =>
        Left(s"incompatible domains: ${producer.name}.${out.name}=${out.domain}, " +
          s"${consumer.name}.${in.name}=${in.domain}")
      case _ => Right(())
    }
  }
}

/**
  * Parameterized manifests for the modules implemented in the current library.
  * Factories mirror hardware constructor parameters, avoiding misleading fixed
  * widths in the catalog.
  */
object ImplementedModuleManifests {
  import CorrectnessClass._
  import StallBehavior._
  import StateScope._

  def elasticBuffer(domain: StreamDomain): ModuleManifest = ModuleManifest(
    "ElasticBuffer", 1, Vector(PortSchema("in", domain)), Vector(PortSchema("out", domain)),
    Beat, FullyStallable, Structural, Some(1), Some("ElasticBuffer")
  )

  def bytePacker(outBytes: Int): ModuleManifest = ModuleManifest(
    "BytePacker", 1, Vector(PortSchema("in", ByteDomain(1))),
    Vector(PortSchema("out", ByteDomain(outBytes))), Beat, InternallyReserved,
    Structural, Some(1), Some("ByteUnpacker")
  )

  def byteUnpacker(inBytes: Int): ModuleManifest = ModuleManifest(
    "ByteUnpacker", 1, Vector(PortSchema("in", ByteDomain(inBytes))),
    Vector(PortSchema("out", ByteDomain(1))), Beat, InternallyReserved,
    Structural, Some(inBytes), Some("BytePacker")
  )

  def scalarSampleLittleEndianSerializer(
      sampleBits: Int,
      signed: Boolean
  ): ModuleManifest = ModuleManifest(
    "ScalarSampleLittleEndianSerializer", 1,
    Vector(PortSchema("in", SampleDomain(sampleBits, 1, signed))),
    Vector(PortSchema("out", ByteDomain(1))),
    Frame, InternallyReserved, Exact, Some(sampleBits / 8),
    Some("ScalarSampleLittleEndianParser")
  )

  def scalarSampleLittleEndianParser(
      sampleBits: Int,
      signed: Boolean
  ): ModuleManifest = ModuleManifest(
    "ScalarSampleLittleEndianParser", 1,
    Vector(PortSchema("in", ByteDomain(1))),
    Vector(PortSchema("out", SampleDomain(sampleBits, 1, signed))),
    Frame, InternallyReserved, Exact, Some(1),
    Some("ScalarSampleLittleEndianSerializer")
  )

  def deltaEncoder(sampleBits: Int): ModuleManifest = ModuleManifest(
    "DeltaEncoder", 1, Vector(PortSchema("in", SampleDomain(sampleBits, 1, signed = true))),
    Vector(PortSchema("out", CodeDomain(sampleBits + 1, 1, "signed-delta"))),
    Frame, FullyStallable, Exact, Some(1), Some("DeltaDecoder")
  )

  def deltaDecoder(sampleBits: Int): ModuleManifest = ModuleManifest(
    "DeltaDecoder", 1, Vector(PortSchema("in", CodeDomain(sampleBits + 1, 1, "signed-delta"))),
    Vector(PortSchema("out", SampleDomain(sampleBits, 1, signed = true))),
    Frame, FullyStallable, Exact, Some(1), Some("DeltaEncoder")
  )

  def zigZagEncoder(codeBits: Int): ModuleManifest = ModuleManifest(
    "ZigZagEncoder", 1, Vector(PortSchema("in", CodeDomain(codeBits, 1, "signed-delta"))),
    Vector(PortSchema("out", CodeDomain(codeBits, 1, "zigzag-unsigned"))),
    Stateless, FullyStallable, Exact, Some(1), Some("ZigZagDecoder")
  )

  def zigZagDecoder(codeBits: Int): ModuleManifest = ModuleManifest(
    "ZigZagDecoder", 1, Vector(PortSchema("in", CodeDomain(codeBits, 1, "zigzag-unsigned"))),
    Vector(PortSchema("out", CodeDomain(codeBits, 1, "signed-delta"))),
    Stateless, FullyStallable, Exact, Some(1), Some("ZigZagEncoder")
  )

  def uleb128Encoder(codeBits: Int): ModuleManifest = ModuleManifest(
    "Uleb128Encoder", 1, Vector(PortSchema("in", CodeDomain(codeBits, 1, "zigzag-unsigned"))),
    Vector(PortSchema("out", ByteDomain(1))), Beat, InternallyReserved,
    Exact, Some((codeBits + 6) / 7), Some("Uleb128Decoder")
  )

  def uleb128Decoder(codeBits: Int): ModuleManifest = ModuleManifest(
    "Uleb128Decoder", 1, Vector(PortSchema("in", ByteDomain(1))),
    Vector(PortSchema("out", CodeDomain(codeBits, 1, "zigzag-unsigned"))),
    Beat, InternallyReserved, Exact, Some(1), Some("Uleb128Encoder")
  )

  def boundedSymbolHistogram(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxAlphabetSize: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSymbolHistogram", 1,
    Vector(
      PortSchema("cfg", SymbolHistogramConfigDomain(
        symbolBits, maxFrameSymbols, maxAlphabetSize
      )),
      PortSchema("in", EntropySymbolDomain(symbolBits))
    ),
    Vector(PortSchema("out", SymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxAlphabetSize
    ))),
    Frame, InternallyReserved, Structural, Some(1), None
  )

  def boundedSparseSymbolHistogram(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseSymbolHistogram", 1,
    Vector(
      PortSchema("cfg", SparseSymbolHistogramConfigDomain(
        symbolBits, maxFrameSymbols, maxEntries
      )),
      PortSchema("in", EntropySymbolDomain(symbolBits))
    ),
    Vector(PortSchema("out", SparseSymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxEntries
    ))),
    Frame, InternallyReserved, Structural, Some(1), None
  )

  def boundedSparseSymbolHistogramPipelined(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseSymbolHistogramPipelined", 1,
    Vector(
      PortSchema("cfg", SparseSymbolHistogramConfigDomain(
        symbolBits, maxFrameSymbols, maxEntries
      )),
      PortSchema("in", EntropySymbolDomain(symbolBits))
    ),
    Vector(PortSchema("out", SparseSymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxEntries
    ))),
    Frame, InternallyReserved, Structural, Some(1), None
  )

  def boundedSparseSymbolHistogramIterative(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseSymbolHistogramIterative", 1,
    Vector(
      PortSchema("cfg", SparseSymbolHistogramConfigDomain(
        symbolBits, maxFrameSymbols, maxEntries
      )),
      PortSchema("in", EntropySymbolDomain(symbolBits))
    ),
    Vector(PortSchema("out", SparseSymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxEntries
    ))),
    Frame, InternallyReserved, Structural, Some(1), None
  )

  def boundedSparseSymbolHistogramStreamed(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseSymbolHistogramStreamed", 1,
    Vector(
      PortSchema("cfg", SparseSymbolHistogramConfigDomain(
        symbolBits, maxFrameSymbols, maxEntries
      )),
      PortSchema("in", EntropySymbolDomain(symbolBits))
    ),
    Vector(
      PortSchema("summary", SparseSymbolHistogramSummaryDomain(
        symbolBits, maxFrameSymbols, maxEntries
      )),
      PortSchema("out", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxEntries
      ))
    ),
    Frame, InternallyReserved, Structural, None, None
  )

  /**
    * Timing-oriented physical variant of the exact streamed sparse histogram.
    * The semantic ports deliberately match the register implementation, while
    * the sorted entries are retained in one explicitly addressed block RAM.
    */
  def boundedSparseSymbolHistogramStreamedBlockRam(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedSparseSymbolHistogramStreamedBlockRam", 1,
    Vector(
      PortSchema("cfg", SparseSymbolHistogramConfigDomain(
        symbolBits, maxFrameSymbols, maxEntries
      )),
      PortSchema("in", EntropySymbolDomain(symbolBits))
    ),
    Vector(
      PortSchema("summary", SparseSymbolHistogramSummaryDomain(
        symbolBits, maxFrameSymbols, maxEntries
      )),
      PortSchema("out", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, maxEntries
      ))
    ),
    Frame, InternallyReserved, Structural, None, None
  )

  /**
    * One-symbol-per-cycle counting variant for a complete small alphabet.
    * It preserves the narrow streamed sparse-histogram contract while trading
    * a register counter bank for deterministic input throughput.
    */
  def denseAlphabetHistogramStreamed(
      symbolBits: Int,
      maxFrameSymbols: Int,
      alphabetSize: Int
  ): ModuleManifest = ModuleManifest(
    "DenseAlphabetHistogramStreamed", 1,
    Vector(
      PortSchema("cfg", SparseSymbolHistogramConfigDomain(
        symbolBits, maxFrameSymbols, alphabetSize
      )),
      PortSchema("in", EntropySymbolDomain(symbolBits))
    ),
    Vector(
      PortSchema("summary", SparseSymbolHistogramSummaryDomain(
        symbolBits, maxFrameSymbols, alphabetSize
      )),
      PortSchema("out", SparseSymbolFrequencyEntryDomain(
        symbolBits, maxFrameSymbols, alphabetSize
      ))
    ),
    Frame, InternallyReserved, Structural, None, None

  )
  def boundedHuffmanCodebookBuilder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxAlphabetSize: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "BoundedHuffmanCodebookBuilder", 1,
    Vector(PortSchema("in", SymbolHistogramRecordDomain(
      symbolBits, maxFrameSymbols, maxAlphabetSize
    ))),
    Vector(PortSchema("out", HuffmanCodebookDomain(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
    ))),
    Frame, InternallyReserved, Structural, None, None
  )

  def huffmanPrefixEncoder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "HuffmanPrefixEncoder", 1,
    Vector(
      PortSchema("codebook", HuffmanCodebookDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
      )),
      PortSchema("in", EntropySymbolDomain(symbolBits))
    ),
    Vector(PortSchema("out", EntropyBitDomain)),
    Frame, InternallyReserved, Exact, Some(maxCodeBits),
    Some("HuffmanPrefixDecoder")
  )

  def huffmanPrefixEncoderAddressed(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = {
    require(symbolBits >= 1 && symbolBits <= 8)
    ModuleManifest(
    "HuffmanPrefixEncoderAddressed", 1,
    Vector(
      PortSchema("cfg", HuffmanCodebookLoadConfigDomain(
        maxFrameSymbols, maxCodeEntries)),
      PortSchema("entry", HuffmanCodebookEntryDomain(
        symbolBits, maxCodeEntries, maxCodeBits)),
      PortSchema("in", EntropySymbolDomain(symbolBits))
    ),
    Vector(PortSchema("out", EntropyBitDomain)),
    Frame, InternallyReserved, Exact, Some(maxCodeBits),
    None
    )
  }

  def huffmanPrefixDecoder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): ModuleManifest = ModuleManifest(
    "HuffmanPrefixDecoder", 1,
    Vector(
      PortSchema("codebook", HuffmanCodebookDomain(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits
      )),
      PortSchema("in", EntropyBitDomain)
    ),
    Vector(PortSchema("out", EntropySymbolDomain(symbolBits))),
    Frame, InternallyReserved, Exact, Some(1),
    Some("HuffmanPrefixEncoder")
  )


  def streamVByteWidthClassifier(valueBits: Int): ModuleManifest = ModuleManifest(
    "StreamVByteWidthClassifier", 1,
    Vector(PortSchema("in", SampleDomain(valueBits, 4, signed = false))),
    Vector(PortSchema("out", StreamVByteClassifiedGroupDomain(valueBits))),
    Stateless, FullyStallable, Exact, Some(1), None
  )

  def streamVByteControlKeyPacker(valueBits: Int): ModuleManifest = ModuleManifest(
    "StreamVByteControlKeyPacker", 1,
    Vector(PortSchema("in", StreamVByteClassifiedGroupDomain(valueBits))),
    Vector(PortSchema("out", StreamVByteKeyedGroupDomain(valueBits))),
    Stateless, FullyStallable, Exact, Some(1), None
  )

  def streamVByteDataGroupEmitter(valueBits: Int): ModuleManifest = ModuleManifest(
    "StreamVByteDataGroupEmitter", 1,
    Vector(PortSchema("in", StreamVByteKeyedGroupDomain(valueBits))),
    Vector(PortSchema("out", StreamVByteEncodedGroupDomain(valueBits))),
    Stateless, FullyStallable, Exact, Some(1), None
  )

  def streamVByteControlKeyParser(valueBits: Int): ModuleManifest = ModuleManifest(
    "StreamVByteControlKeyParser", 1,
    Vector(PortSchema("in", StreamVByteKeyGroupDomain(valueBits))),
    Vector(PortSchema("out", StreamVByteDecodedControlDomain(valueBits))),
    Stateless, FullyStallable, Exact, Some(1), None
  )

  def streamVByteValueAssembler(valueBits: Int): ModuleManifest = ModuleManifest(
    "StreamVByteValueAssembler", 1,
    Vector(
      PortSchema("control", StreamVByteDecodedControlDomain(valueBits)),
      PortSchema("data", StreamVByteDataGroupDomain(valueBits))
    ),
    Vector(PortSchema("out", SampleDomain(valueBits, 4, signed = false))),
    Stateless, FullyStallable, Exact, Some(1), None
  )

  def streamVByteHeaderSerializer(valueBits: Int): ModuleManifest = ModuleManifest(
    "StreamVByteHeaderSerializer", 1, Vector.empty,
    Vector(PortSchema("out", FormatByteDomain(1, s"SVBIHeader-$valueBits-v1"))),
    Frame, InternallyReserved, Exact, Some(16), Some("StreamVByteHeaderParser")
  )

  def streamVByteHeaderParser(valueBits: Int): ModuleManifest = ModuleManifest(
    "StreamVByteHeaderParser", 1,
    Vector(PortSchema("in", FormatByteDomain(1, s"SVBIHeader-$valueBits-v1"))),
    Vector(PortSchema("out", StreamVByteHeaderDomain(valueBits))),
    Frame, InternallyReserved, Structural, Some(1), Some("StreamVByteHeaderSerializer")
  )

  def streamVByteLayoutWriter(valueBits: Int): ModuleManifest = ModuleManifest(
    "StreamVByteLayoutWriter", 1,
    Vector(PortSchema("in", StreamVByteEncodedGroupDomain(valueBits))),
    Vector(PortSchema("out", FormatByteDomain(1, s"StreamVByteBody-$valueBits-v1"))),
    Frame, InternallyReserved, Exact, Some(17), Some("StreamVByteLayoutReader")
  )

  def streamVByteLayoutReader(valueBits: Int): ModuleManifest = ModuleManifest(
    "StreamVByteLayoutReader", 1,
    Vector(PortSchema("in", FormatByteDomain(1, s"StreamVByteBody-$valueBits-v1"))),
    Vector(PortSchema("out", StreamVByteEncodedGroupDomain(valueBits))),
    Frame, InternallyReserved, Exact, Some(1), Some("StreamVByteLayoutWriter")
  )

  def streamVByteEncodedGroupSplitter(valueBits: Int): ModuleManifest = ModuleManifest(
    "StreamVByteEncodedGroupSplitter", 1,
    Vector(PortSchema("in", StreamVByteEncodedGroupDomain(valueBits))),
    Vector(
      PortSchema("key", StreamVByteKeyGroupDomain(valueBits)),
      PortSchema("data", StreamVByteDataGroupDomain(valueBits))
    ),
    Beat, InternallyReserved, Exact, Some(1), None
  )

  def streamVByteSimpleIntCompressor(
      valueBits: Int,
      outBytes: Int
  ): ModuleManifest = ModuleManifest(
    "StreamVByteSimpleIntCompressor", 1,
    Vector(PortSchema("in", SampleDomain(valueBits, 4, signed = false))),
    Vector(PortSchema("out", FormatByteDomain(outBytes, s"SVBI-$valueBits-v1"))),
    Frame, InternallyReserved, Exact, Some(33), Some("StreamVByteSimpleIntDecompressor")
  )

  def streamVByteSimpleIntDecompressor(
      valueBits: Int,
      inBytes: Int
  ): ModuleManifest = ModuleManifest(
    "StreamVByteSimpleIntDecompressor", 1,
    Vector(PortSchema("in", FormatByteDomain(inBytes, s"SVBI-$valueBits-v1"))),
    Vector(PortSchema("out", SampleDomain(valueBits, 4, signed = false))),
    Frame, InternallyReserved, Exact, Some(4), Some("StreamVByteSimpleIntCompressor")
  )

  def szpRationalQuantizer(sampleBits: Int): ModuleManifest = ModuleManifest(
    "SzpRationalQuantizer", 1,
    Vector(PortSchema("in", SampleDomain(sampleBits, 1, signed = false))),
    Vector(PortSchema("out", CodeDomain(32, 1, "szp-quantized-index"))),
    Frame, FullyStallable, Structural, Some(1), Some("SzpRationalDequantizer")
  )

  def szpRationalDequantizer(sampleBits: Int): ModuleManifest = ModuleManifest(
    "SzpRationalDequantizer", 1,
    Vector(PortSchema("in", CodeDomain(32, 1, "szp-quantized-index"))),
    Vector(PortSchema("out", SampleDomain(sampleBits, 1, signed = false))),
    Frame, FullyStallable,
    AbsoluteErrorBound("0 <= source - reconstructed < errNumer/errDenom"),
    Some(1), Some("SzpRationalQuantizer")
  )

  def szpQuantizedDeltaEncoder: ModuleManifest = ModuleManifest(
    "SzpQuantizedDeltaEncoder", 1,
    Vector(PortSchema("in", CodeDomain(32, 1, "szp-quantized-index"))),
    Vector(PortSchema("out", CodeDomain(33, 1, "szp-signed-delta"))),
    Frame, FullyStallable, Exact, Some(1), Some("SzpQuantizedDeltaDecoder")
  )

  def szpQuantizedDeltaDecoder: ModuleManifest = ModuleManifest(
    "SzpQuantizedDeltaDecoder", 1,
    Vector(PortSchema("in", CodeDomain(33, 1, "szp-signed-delta"))),
    Vector(PortSchema("out", CodeDomain(32, 1, "szp-quantized-index"))),
    Frame, FullyStallable, Exact, Some(1), Some("SzpQuantizedDeltaEncoder")
  )

  def szpSignMagnitudeSplitter: ModuleManifest = ModuleManifest(
    "SzpSignMagnitudeSplitter", 1,
    Vector(PortSchema("in", CodeDomain(33, 1, "szp-signed-delta"))),
    Vector(PortSchema("out", SzpSignMagnitudeBeatDomain)),
    Stateless, FullyStallable, Exact, Some(1), Some("SzpSignMagnitudeJoiner")
  )

  def szpSignMagnitudeJoiner: ModuleManifest = ModuleManifest(
    "SzpSignMagnitudeJoiner", 1,
    Vector(PortSchema("in", SzpSignMagnitudeBeatDomain)),
    Vector(PortSchema("out", CodeDomain(33, 1, "szp-signed-delta"))),
    Beat, FullyStallable, Exact, Some(1), Some("SzpSignMagnitudeSplitter")
  )

  def szpBlockCollector(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpSignMagnitudeBlockCollector", 1,
    Vector(PortSchema("in", SzpSignMagnitudeBeatDomain)),
    Vector(PortSchema("out", SzpSignMagnitudeBlockDomain(maxBlockSize))),
    Block, InternallyReserved, Structural, Some(1), Some("SzpSignMagnitudeBlockExpander")
  )

  def szpMagnitudeBitWidth(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpMagnitudeBitWidth", 1,
    Vector(PortSchema("in", SzpSignMagnitudeBlockDomain(maxBlockSize))),
    Vector(PortSchema("out", SzpAnalyzedBlockDomain(maxBlockSize))),
    Stateless, FullyStallable, Structural, Some(1), None
  )

  def szpSignPacker(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpSignPacker", 1,
    Vector(PortSchema("in", SzpAnalyzedBlockDomain(maxBlockSize))),
    Vector(PortSchema("out", SzpSignedBlockDomain(maxBlockSize))),
    Stateless, FullyStallable, Exact, Some(1), Some("SzpSignUnpacker")
  )

  def szpSignUnpacker(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpSignUnpacker", 1,
    Vector(PortSchema("in", SzpSignedBlockDomain(maxBlockSize))),
    Vector(PortSchema("out", SzpAnalyzedBlockDomain(maxBlockSize))),
    Stateless, FullyStallable, Exact, Some(1), Some("SzpSignPacker")
  )

  def szpMagnitudePacker(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpMagnitudePacker", 1,
    Vector(PortSchema("in", SzpSignedBlockDomain(maxBlockSize))),
    Vector(PortSchema("out", SzpPackedBlockDomain(maxBlockSize))),
    Stateless, FullyStallable, Exact, Some(1), Some("SzpMagnitudeUnpacker")
  )

  def szpMagnitudeUnpacker(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpMagnitudeUnpacker", 1,
    Vector(PortSchema("in", SzpPackedBlockDomain(maxBlockSize))),
    Vector(PortSchema("out", SzpSignedBlockDomain(maxBlockSize))),
    Stateless, FullyStallable, Exact, Some(1), Some("SzpMagnitudePacker")
  )

  def szpBlockExpander(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpSignMagnitudeBlockExpander", 1,
    Vector(PortSchema("in", SzpAnalyzedBlockDomain(maxBlockSize))),
    Vector(PortSchema("out", SzpSignMagnitudeBeatDomain)),
    Block, InternallyReserved, Structural, Some(maxBlockSize),
    Some("SzpSignMagnitudeBlockCollector")
  )

  def szpHeaderSerializer(valueBits: Int, maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpHeaderSerializer", 1,
    Vector(PortSchema("first", CodeDomain(33, 1, "szp-signed-delta"))),
    Vector(PortSchema("out", FormatByteDomain(1, s"SZpHeader-$valueBits-v1"))),
    Frame, InternallyReserved, Exact, Some(14), Some("SzpHeaderParser")
  )

  def szpHeaderParser(valueBits: Int, maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpHeaderParser", 1,
    Vector(PortSchema("in", FormatByteDomain(1, s"SZpHeader-$valueBits-v1"))),
    Vector(PortSchema("out", SzpHeaderDomain(valueBits, maxBlockSize))),
    Frame, InternallyReserved, Structural, Some(1), Some("SzpHeaderSerializer")
  )

  def szpBlockSerializer(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpBlockSerializer", 1,
    Vector(PortSchema("in", SzpPackedBlockDomain(maxBlockSize))),
    Vector(PortSchema("out", FormatByteDomain(1, s"SZpBody-$maxBlockSize-v1"))),
    Block, InternallyReserved, Exact, Some(265), Some("SzpBlockParser")
  )

  def szpBlockParser(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzpBlockParser", 1,
    Vector(PortSchema("in", FormatByteDomain(1, s"SZpBody-$maxBlockSize-v1"))),
    Vector(PortSchema("out", SzpPackedBlockDomain(maxBlockSize))),
    Block, InternallyReserved, Structural, Some(1), Some("SzpBlockSerializer")
  )

  def szpSimpleIntCompressor(
      valueBits: Int,
      maxBlockSize: Int,
      outBytes: Int
  ): ModuleManifest = ModuleManifest(
    "SzpSimpleIntCompressor", 1,
    Vector(PortSchema("in", SampleDomain(valueBits, 1, signed = false))),
    Vector(PortSchema("out", FormatByteDomain(outBytes, s"SZp-$valueBits-v1"))),
    Frame, InternallyReserved,
    AbsoluteErrorBound("0 <= source - reconstructed < errNumer/errDenom"),
    Some(16), Some("SzpSimpleIntDecompressor")
  )

  def szpSimpleIntDecompressor(
      valueBits: Int,
      maxBlockSize: Int,
      inBytes: Int
  ): ModuleManifest = ModuleManifest(
    "SzpSimpleIntDecompressor", 1,
    Vector(PortSchema("in", FormatByteDomain(inBytes, s"SZp-$valueBits-v1"))),
    Vector(PortSchema("out", SampleDomain(valueBits, 1, signed = false))),
    Frame, InternallyReserved,
    AbsoluteErrorBound("0 <= source - reconstructed < errNumer/errDenom"),
    Some(1), Some("SzpSimpleIntCompressor")
  )

  def blockScheduler(sampleBits: Int, maxBlockSize: Int, signed: Boolean): ModuleManifest =
    ModuleManifest(
      "BlockScheduler", 1,
      Vector(PortSchema("in", SampleDomain(sampleBits, 1, signed))),
      Vector(PortSchema("out", BlockSampleDomain(sampleBits, maxBlockSize, signed))),
      Frame, FullyStallable, Structural, Some(1), None
    )

  def blockCollector(sampleBits: Int, maxBlockSize: Int, signed: Boolean): ModuleManifest =
    ModuleManifest(
      "BlockCollector", 1,
      Vector(PortSchema("in", BlockSampleDomain(sampleBits, maxBlockSize, signed))),
      Vector(PortSchema("out", SampleBlockDomain(sampleBits, maxBlockSize, signed))),
      Block, InternallyReserved, Structural, Some(1), None
    )

  def blockMinMax(sampleBits: Int, maxBlockSize: Int, signed: Boolean): ModuleManifest =
    ModuleManifest(
      "BlockMinMax", 1,
      Vector(PortSchema("in", SampleBlockDomain(sampleBits, maxBlockSize, signed))),
      Vector(PortSchema("out", MinMaxBlockDomain(sampleBits, maxBlockSize, signed))),
      Stateless, FullyStallable, Structural, Some(1), None
    )

  def bitWidthDetector(sampleBits: Int, maxBlockSize: Int, signed: Boolean): ModuleManifest =
    ModuleManifest(
      "BitWidthDetector", 1,
      Vector(PortSchema("in", MinMaxBlockDomain(sampleBits, maxBlockSize, signed))),
      Vector(PortSchema("out", AnalyzedBlockDomain(sampleBits, maxBlockSize, signed))),
      Stateless, FullyStallable, Structural, Some(1), None
    )

  def blockOffsetEncoder(sampleBits: Int, maxBlockSize: Int, signed: Boolean): ModuleManifest =
    ModuleManifest(
      "BlockOffsetEncoder", 1,
      Vector(PortSchema("in", AnalyzedBlockDomain(sampleBits, maxBlockSize, signed))),
      Vector(PortSchema("out", OffsetBlockDomain(sampleBits, maxBlockSize, signed))),
      Stateless, FullyStallable, Exact, Some(1), Some("BlockOffsetDecoder")
    )

  def fixedWidthBlockPacker(
      sampleBits: Int,
      maxBlockSize: Int,
      signed: Boolean,
      meaning: String = "exact-minimum-offset"
  ): ModuleManifest =
    ModuleManifest(
      "FixedWidthBlockPacker", 1,
      Vector(PortSchema("in", OffsetBlockDomain(sampleBits, maxBlockSize, signed, meaning))),
      Vector(PortSchema("out", PackedBlockDomain(sampleBits, maxBlockSize, signed, meaning))),
      Stateless, FullyStallable, Exact, Some(1), Some("FixedWidthBlockUnpacker")
    )

  def fixedWidthBlockUnpacker(
      sampleBits: Int,
      maxBlockSize: Int,
      signed: Boolean,
      meaning: String = "exact-minimum-offset"
  ): ModuleManifest =
    ModuleManifest(
      "FixedWidthBlockUnpacker", 1,
      Vector(PortSchema("in", PackedBlockDomain(sampleBits, maxBlockSize, signed, meaning))),
      Vector(PortSchema("out", OffsetBlockDomain(sampleBits, maxBlockSize, signed, meaning))),
      Stateless, FullyStallable, Exact, Some(1), Some("FixedWidthBlockPacker")
    )

  def blockOffsetDecoder(sampleBits: Int, maxBlockSize: Int, signed: Boolean): ModuleManifest =
    ModuleManifest(
      "BlockOffsetDecoder", 1,
      Vector(PortSchema("in", OffsetBlockDomain(sampleBits, maxBlockSize, signed))),
      Vector(PortSchema("out", SampleBlockDomain(sampleBits, maxBlockSize, signed))),
      Stateless, FullyStallable, Exact, Some(1), Some("BlockOffsetEncoder")
    )

  def iterativeUnsignedDivider(bits: Int): ModuleManifest = ModuleManifest(
    "IterativeUnsignedDivider", 1,
    Vector(PortSchema("in", UnsignedDivisionRequestDomain(bits))),
    Vector(PortSchema("out", UnsignedDivisionResultDomain(bits))),
    Beat, InternallyReserved, Exact, Some(1), None
  )

  def blockStepQuantizer(sampleBits: Int, maxBlockSize: Int): ModuleManifest =
    ModuleManifest(
      "BlockStepQuantizer", 1,
      Vector(PortSchema("in", MinMaxBlockDomain(sampleBits, maxBlockSize, signed = false))),
      Vector(PortSchema("out", OffsetBlockDomain(
        sampleBits, maxBlockSize, signedBase = false, meaning = "rounded-step-index"
      ))),
      Frame, FullyStallable, AbsoluteErrorBound("floor(quantStep / 2)"),
      Some(1), Some("BlockStepDequantizer")
    )

  def blockStepDequantizer(sampleBits: Int, maxBlockSize: Int): ModuleManifest =
    ModuleManifest(
      "BlockStepDequantizer", 1,
      Vector(PortSchema("in", OffsetBlockDomain(
        sampleBits, maxBlockSize, signedBase = false, meaning = "rounded-step-index"
      ))),
      Vector(PortSchema("out", SampleBlockDomain(sampleBits, maxBlockSize, signed = false))),
      Frame, FullyStallable, AbsoluteErrorBound("floor(quantStep / 2)"),
      Some(1), Some("BlockStepQuantizer")
    )

  def blockExpander(sampleBits: Int, maxBlockSize: Int, signed: Boolean): ModuleManifest =
    ModuleManifest(
      "BlockExpander", 1,
      Vector(PortSchema("in", SampleBlockDomain(sampleBits, maxBlockSize, signed))),
      Vector(PortSchema("out", SampleDomain(sampleBits, 1, signed))),
      Block, InternallyReserved, Structural, Some(maxBlockSize), None
    )


  def zfpBlockCollector: ModuleManifest = ModuleManifest(
    "ZfpBlockCollector", 1,
    Vector(PortSchema("in", BlockSampleDomain(32, 4, signed = true))),
    Vector(PortSchema("out", ZfpInt32SpatialBlockDomain)),
    Block, InternallyReserved, Structural, Some(1), Some("ZfpBlockExpander")
  )

  def zfpReversibleLorenzoTransform: ModuleManifest = ModuleManifest(
    "ZfpReversibleLorenzoTransform", 1,
    Vector(PortSchema("in", ZfpInt32SpatialBlockDomain)),
    Vector(PortSchema("out", ZfpInt32LiftedBlockDomain)),
    Stateless, FullyStallable, Exact, Some(1),
    Some("ZfpInverseReversibleLorenzoTransform")
  )

  def zfpInverseReversibleLorenzoTransform: ModuleManifest = ModuleManifest(
    "ZfpInverseReversibleLorenzoTransform", 1,
    Vector(PortSchema("in", ZfpInt32LiftedBlockDomain)),
    Vector(PortSchema("out", ZfpInt32SpatialBlockDomain)),
    Stateless, FullyStallable, Exact, Some(1),
    Some("ZfpReversibleLorenzoTransform")
  )

  def zfpNegabinaryMapper: ModuleManifest = ModuleManifest(
    "ZfpNegabinaryMapper", 1,
    Vector(PortSchema("in", ZfpInt32LiftedBlockDomain)),
    Vector(PortSchema("out", ZfpInt32MappedBlockDomain)),
    Stateless, FullyStallable, Exact, Some(1), Some("ZfpNegabinaryUnmapper")
  )

  def zfpNegabinaryUnmapper: ModuleManifest = ModuleManifest(
    "ZfpNegabinaryUnmapper", 1,
    Vector(PortSchema("in", ZfpInt32MappedBlockDomain)),
    Vector(PortSchema("out", ZfpInt32LiftedBlockDomain)),
    Stateless, FullyStallable, Exact, Some(1), Some("ZfpNegabinaryMapper")
  )

  def zfpReversiblePrecisionDetector: ModuleManifest = ModuleManifest(
    "ZfpReversiblePrecisionDetector", 1,
    Vector(PortSchema("in", ZfpInt32MappedBlockDomain)),
    Vector(PortSchema("out", ZfpInt32PrecisionBlockDomain)),
    Stateless, FullyStallable, Structural, Some(1), None
  )

  def zfpPrecisionPrefixEncoder: ModuleManifest = ModuleManifest(
    "ZfpPrecisionPrefixEncoder", 1,
    Vector(PortSchema("in", ZfpInt32PrecisionBlockDomain)),
    Vector(PortSchema("out", ZfpInt32PrefixedBlockDomain)),
    Stateless, FullyStallable, Exact, Some(1), Some("ZfpPrecisionPrefixDecoder")
  )

  def zfpEmbeddedBitPlaneEncoder: ModuleManifest = ModuleManifest(
    "ZfpEmbeddedBitPlaneEncoder", 1,
    Vector(PortSchema("in", ZfpInt32PrefixedBlockDomain)),
    Vector(PortSchema("out", ZfpInt32EmbeddedBlockDomain)),
    Block, InternallyReserved, Exact, Some(1), Some("ZfpEmbeddedBitPlaneDecoder")
  )

  def zfpEmbeddedBitPlaneDecoder: ModuleManifest = ModuleManifest(
    "ZfpEmbeddedBitPlaneDecoder", 1,
    Vector(PortSchema("in", ZfpInt32EmbeddedBlockDomain)),
    Vector(PortSchema("out", ZfpInt32PrefixedBlockDomain)),
    Block, InternallyReserved, Exact, Some(1), Some("ZfpEmbeddedBitPlaneEncoder")
  )

  def lsbBitReservoirWriter(
      maxFieldBits: Int,
      wordBits: Int
  ): ModuleManifest = ModuleManifest(
    "LsbBitReservoirWriter", 1,
    Vector(PortSchema("in", LsbBitFieldDomain(maxFieldBits))),
    Vector(PortSchema("out", LsbBitWordDomain(wordBits))),
    Frame, InternallyReserved, Exact,
    Some(((BigInt(maxFieldBits) + 2 * BigInt(wordBits) - 2) /
      wordBits).toInt),
    Some("LsbBitReservoirReader")
  )

  def lsbBitReservoirReader(
      maxReadBits: Int,
      wordBits: Int
  ): ModuleManifest = ModuleManifest(
    "LsbBitReservoirReader", 1,
    Vector(
      PortSchema("in", LsbBitWordDomain(wordBits)),
      PortSchema("request", LsbBitReadRequestDomain(maxReadBits))
    ),
    Vector(PortSchema("out", LsbBitReadResponseDomain(maxReadBits))),
    Frame, InternallyReserved, Exact, Some(1),
    Some("LsbBitReservoirWriter")
  )

  def zfpEmbeddedRecordSerializer: ModuleManifest = ModuleManifest(
    "ZfpEmbeddedRecordSerializer", 1,
    Vector(PortSchema("in", ZfpInt32EmbeddedBlockDomain)),
    Vector(PortSchema("out", LsbBitFieldDomain(136))),
    Stateless, FullyStallable, Exact, Some(1), None
  )

  def zfpEmbeddedStreamWriter: ModuleManifest = ModuleManifest(
    "ZfpEmbeddedStreamWriter", 1,
    Vector(PortSchema("in", ZfpInt32EmbeddedBlockDomain)),
    Vector(PortSchema("out", LsbBitWordDomain(64))),
    Frame, InternallyReserved, Exact, Some(3),
    Some("ZfpEmbeddedStreamReader")
  )

  def zfpEmbeddedStreamReader: ModuleManifest = ModuleManifest(
    "ZfpEmbeddedStreamReader", 1,
    Vector(
      PortSchema("config", ZfpInt32EmbeddedStreamConfigDomain),
      PortSchema("in", LsbBitWordDomain(64))
    ),
    Vector(PortSchema("out", ZfpInt32EmbeddedBlockDomain)),
    Frame, InternallyReserved, Exact, Some(1),
    Some("ZfpEmbeddedStreamWriter")
  )

  def zfpHeaderSerializer: ModuleManifest = ModuleManifest(
    "ZfpHeaderSerializer", 1,
    Vector(PortSchema("in", ZfpInt32EmbeddedStreamConfigDomain)),
    Vector(PortSchema("out", LsbBitFieldDomain(96))),
    Frame, InternallyReserved, Exact, Some(1), Some("ZfpHeaderParser")
  )

  def zfpHeaderParser: ModuleManifest = ModuleManifest(
    "ZfpHeaderParser", 1,
    Vector(PortSchema("in", LsbBitFieldDomain(96))),
    Vector(PortSchema("out", ZfpInt32DecodedHeaderDomain)),
    Frame, InternallyReserved, Exact, Some(1), Some("ZfpHeaderSerializer")
  )

  def zfpEmbeddedRecordParser: ModuleManifest = ModuleManifest(
    "ZfpEmbeddedRecordParser", 1,
    Vector(
      PortSchema("config", ZfpInt32EmbeddedStreamConfigDomain),
      PortSchema("response", LsbBitReadResponseDomain(64))
    ),
    Vector(
      PortSchema("request", LsbBitReadRequestDomain(64)),
      PortSchema("out", ZfpInt32EmbeddedBlockDomain)
    ),
    Frame, InternallyReserved, Exact, Some(1),
    Some("ZfpEmbeddedRecordSerializer")
  )

  def lsbWordToByteStream: ModuleManifest = ModuleManifest(
    "LsbWordToByteStream", 1,
    Vector(PortSchema("in", LsbBitWordDomain(64))),
    Vector(PortSchema("out", FormatByteDomain(1, "ZfpReversibleInt32File-v5"))),
    Frame, InternallyReserved, Exact, Some(8), Some("ByteStreamToLsbWord")
  )

  def byteStreamToLsbWord: ModuleManifest = ModuleManifest(
    "ByteStreamToLsbWord", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "ZfpReversibleInt32File-v5"))),
    Vector(PortSchema("out", LsbBitWordDomain(64))),
    Frame, InternallyReserved, Exact, Some(1), Some("LsbWordToByteStream")
  )

  def zfpInt32FileWriter: ModuleManifest = ModuleManifest(
    "ZfpInt32FileWriter", 1,
    Vector(
      PortSchema("config", ZfpInt32EmbeddedStreamConfigDomain),
      PortSchema("in", ZfpInt32EmbeddedBlockDomain)
    ),
    Vector(PortSchema("out", LsbBitWordDomain(64))),
    Frame, InternallyReserved, Exact, Some(3), Some("ZfpInt32FileReader")
  )

  def zfpInt32FileReader: ModuleManifest = ModuleManifest(
    "ZfpInt32FileReader", 1,
    Vector(
      PortSchema("config", ZfpInt32FileReadCommandDomain),
      PortSchema("in", LsbBitWordDomain(64))
    ),
    Vector(
      PortSchema("header", ZfpInt32DecodedHeaderDomain),
      PortSchema("out", ZfpInt32EmbeddedBlockDomain)
    ),
    Frame, InternallyReserved, Exact, Some(1), Some("ZfpInt32FileWriter")
  )

  def zfpSimpleIntCompressor(outBytes: Int): ModuleManifest = ModuleManifest(
    "ZfpSimpleIntCompressor", 1,
    Vector(PortSchema("in", SampleDomain(32, 1, signed = true))),
    Vector(PortSchema("out", FormatByteDomain(
      outBytes, "ZfpReversibleInt32File-v5"
    ))),
    Frame, InternallyReserved, Exact, Some(outBytes),
    Some("ZfpSimpleIntDecompressor")
  )

  def zfpSimpleIntDecompressor(inBytes: Int): ModuleManifest = ModuleManifest(
    "ZfpSimpleIntDecompressor", 1,
    Vector(PortSchema("in", FormatByteDomain(
      inBytes, "ZfpReversibleInt32File-v5"
    ))),
    Vector(PortSchema("out", SampleDomain(32, 1, signed = true))),
    Frame, InternallyReserved, Exact, Some(1),
    Some("ZfpSimpleIntCompressor")
  )

  def zfpPrecisionPrefixDecoder: ModuleManifest = ModuleManifest(
    "ZfpPrecisionPrefixDecoder", 1,
    Vector(PortSchema("in", ZfpInt32PrefixedBlockDomain)),
    Vector(PortSchema("out", ZfpInt32PrecisionBlockDomain)),
    Stateless, FullyStallable, Exact, Some(1), Some("ZfpPrecisionPrefixEncoder")
  )

  def zfpPrecisionMetadataStripper: ModuleManifest = ModuleManifest(
    "ZfpPrecisionMetadataStripper", 1,
    Vector(PortSchema("in", ZfpInt32PrecisionBlockDomain)),
    Vector(PortSchema("out", ZfpInt32MappedBlockDomain)),
    Stateless, FullyStallable, Structural, Some(1), None
  )

  def zfpBlockExpander: ModuleManifest = ModuleManifest(
    "ZfpBlockExpander", 1,
    Vector(PortSchema("in", ZfpInt32SpatialBlockDomain)),
    Vector(PortSchema("out", SampleDomain(32, 1, signed = true))),
    Block, InternallyReserved, Structural, Some(4), Some("ZfpBlockCollector")
  )
  def szxHeaderSerializer(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzxHeaderSerializer", 1, Vector.empty,
    Vector(PortSchema("out", FormatByteDomain(1, "SZxSimpleIntHeader-v1"))),
    Frame, InternallyReserved, Exact, Some(25), Some("SzxHeaderParser")
  )

  def szxHeaderParser(maxBlockSize: Int): ModuleManifest = ModuleManifest(
    "SzxHeaderParser", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "SZxSimpleIntHeader-v1"))),
    Vector(PortSchema("out", SzxHeaderDomain(maxBlockSize))),
    Frame, InternallyReserved, Structural, Some(1), Some("SzxHeaderSerializer")
  )

  def szxBlockSerializer(sampleBits: Int, maxBlockSize: Int): ModuleManifest =
    ModuleManifest(
      "SzxBlockSerializer", 1,
      Vector(PortSchema("in", PackedBlockDomain(
        sampleBits, maxBlockSize, signedBase = false, meaning = "rounded-step-index"
      ))),
      Vector(PortSchema("out", FormatByteDomain(1, "SZxSimpleIntBlock-v1"))),
      Block, InternallyReserved, Exact,
      Some(11 + (maxBlockSize * sampleBits + 7) / 8), Some("SzxBlockParser")
    )

  def szxBlockParser(sampleBits: Int, maxBlockSize: Int): ModuleManifest =
    ModuleManifest(
      "SzxBlockParser", 1,
      Vector(PortSchema("in", FormatByteDomain(1, "SZxSimpleIntBlock-v1"))),
      Vector(PortSchema("out", PackedBlockDomain(
        sampleBits, maxBlockSize, signedBase = false, meaning = "rounded-step-index"
      ))),
      Block, InternallyReserved, Exact, Some(1), Some("SzxBlockSerializer")
    )

  def szxSimpleIntCompressor(sampleBits: Int, maxBlockSize: Int, outBytes: Int): ModuleManifest =
    ModuleManifest(
      "SzxSimpleIntCompressor", 1,
      Vector(PortSchema("in", SampleDomain(sampleBits, 1, signed = false))),
      Vector(PortSchema("out", FormatByteDomain(outBytes, "SZxSimpleInt-v1"))),
      Frame, InternallyReserved, AbsoluteErrorBound("floor(quantStep / 2)"),
      Some(36 + (maxBlockSize * sampleBits + 7) / 8),
      Some("SzxSimpleIntDecompressor")
    )

  def szxSimpleIntDecompressor(sampleBits: Int, maxBlockSize: Int, inBytes: Int): ModuleManifest =
    ModuleManifest(
      "SzxSimpleIntDecompressor", 1,
      Vector(PortSchema("in", FormatByteDomain(inBytes, "SZxSimpleInt-v1"))),
      Vector(PortSchema("out", SampleDomain(sampleBits, 1, signed = false))),
      Frame, InternallyReserved, AbsoluteErrorBound("floor(quantStep / 2)"), Some(maxBlockSize),
      Some("SzxSimpleIntCompressor")
    )

  def deltaVarIntCompressor(sampleBits: Int, outBytes: Int): ModuleManifest = ModuleManifest(
    "DeltaVarIntCompressor", 1,
    Vector(PortSchema("in", SampleDomain(sampleBits, 1, signed = true))),
    Vector(PortSchema("out", ByteDomain(outBytes))), Frame, InternallyReserved,
    Exact, Some(((sampleBits + 7) / 7 + outBytes - 1) / outBytes),
    Some("DeltaVarIntDecompressor")
  )

  def deltaVarIntDecompressor(sampleBits: Int, inBytes: Int): ModuleManifest = ModuleManifest(
    "DeltaVarIntDecompressor", 1,
    Vector(PortSchema("in", ByteDomain(inBytes))),
    Vector(PortSchema("out", SampleDomain(sampleBits, 1, signed = true))),
    Frame, InternallyReserved, Exact, Some(inBytes), Some("DeltaVarIntCompressor")
  )
  def lzFourByteWindowAssembler: ModuleManifest = ModuleManifest(
    "LzFourByteWindowAssembler", 1,
    Vector(PortSchema("in", ByteDomain(1))),
    Vector(PortSchema("out", LzWindowDomain)),
    Frame, InternallyReserved, Structural, Some(1), None
  )

  def lzSourceHistoryCompareScheduler: ModuleManifest = ModuleManifest(
    "LzSourceHistoryCompareScheduler", 1,
    Vector(PortSchema("probe", LzProbeDomain)),
    Vector(PortSchema("out", LzCompareDomain)),
    HistoryWindow, InternallyReserved, Structural, None, None
  )

  def lzSequenceScheduler(maxLiteralBytes: Int): ModuleManifest = ModuleManifest(
    "LzSequenceScheduler", 1,
    Vector(PortSchema("in", LzSequenceDecisionDomain)),
    Vector(PortSchema("out", LzTokenDomain(maxLiteralBytes))),
    Frame, InternallyReserved, Exact, None, Some("LzHistoryReplay")
  )

  def lzGreedyTokenizer(maxLiteralBytes: Int): ModuleManifest = ModuleManifest(
    "LzGreedyTokenizer", 1,
    Vector(PortSchema("in", ByteDomain(1))),
    Vector(PortSchema("out", LzTokenDomain(maxLiteralBytes))),
    Frame, InternallyReserved, Exact, Some(1), Some("LzHistoryReplay")
  )

  def lzLiteralRunPacker(maxLiteralBytes: Int): ModuleManifest = ModuleManifest(
    "LzLiteralRunPacker", 1,
    Vector(PortSchema("in", ByteDomain(1))),
    Vector(PortSchema("out", LzTokenDomain(maxLiteralBytes))),
    Beat, InternallyReserved, Exact, Some(1), Some("LzHistoryReplay")
  )

  def lzFourByteCandidateTable: ModuleManifest = ModuleManifest(
    "LzFourByteCandidateTable", 1,
    Vector(PortSchema("in", LzWindowDomain)),
    Vector(PortSchema("out", LzCandidateDomain)),
    Frame, InternallyReserved, Structural, Some(1), None
  )

  def lzGreedyMatchExtender: ModuleManifest = ModuleManifest(
    "LzGreedyMatchExtender", 1,
    Vector(PortSchema("in", LzCompareDomain)),
    Vector(PortSchema("out", LzMatchDecisionDomain)),
    Beat, InternallyReserved, Structural, Some(1), None
  )

  def lzHistoryReplay(maxLiteralBytes: Int): ModuleManifest = ModuleManifest(
    "LzHistoryReplay", 1,
    Vector(PortSchema("in", LzTokenDomain(maxLiteralBytes))),
    Vector(PortSchema("out", ByteDomain(1))),
    HistoryWindow, InternallyReserved, Exact, None, Some("LzLiteralRunPacker")
  )

  def lz4TokenSequenceAdapter(
      tokenLiteralBytes: Int,
      maxSequenceLiteralBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Lz4TokenSequenceAdapter", 1,
    Vector(PortSchema("in", LzTokenDomain(tokenLiteralBytes))),
    Vector(PortSchema("out", Lz4SequenceDomain(maxSequenceLiteralBytes))),
    Frame, InternallyReserved, Exact, Some(1),
    Some("Lz4SequenceTokenExpander")
  )

  def lz4SequenceTokenExpander(
      maxSequenceLiteralBytes: Int,
      tokenLiteralBytes: Int
  ): ModuleManifest = ModuleManifest(
    "Lz4SequenceTokenExpander", 1,
    Vector(PortSchema("in", Lz4SequenceDomain(maxSequenceLiteralBytes))),
    Vector(PortSchema("out", LzTokenDomain(tokenLiteralBytes))),
    Frame, InternallyReserved, Exact, None,
    Some("Lz4TokenSequenceAdapter")
  )

  def lz4BlockSerializer(maxLiteralBytes: Int): ModuleManifest = ModuleManifest(
    "Lz4BlockSerializer", 1,
    Vector(PortSchema("in", Lz4SequenceDomain(maxLiteralBytes))),
    Vector(PortSchema("out", FormatByteDomain(1, "LZ4Block-v1"))),
    Frame, InternallyReserved, Exact, None, Some("Lz4BlockParser")
  )

  def lz4BlockParser(maxLiteralBytes: Int): ModuleManifest = ModuleManifest(
    "Lz4BlockParser", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "LZ4Block-v1"))),
    Vector(PortSchema("out", Lz4SequenceDomain(maxLiteralBytes))),
    Frame, InternallyReserved, Structural, None, Some("Lz4BlockSerializer")
  )

  def lz4BlockTokenParser(tokenLiteralBytes: Int): ModuleManifest =
    ModuleManifest(
      "Lz4BlockTokenParser", 1,
      Vector(PortSchema("in", FormatByteDomain(1, "LZ4Block-v1"))),
      Vector(PortSchema("out", LzTokenDomain(tokenLiteralBytes))),
      Frame, InternallyReserved, Exact, None, None
    )

  def lz4ContainerWriter: ModuleManifest = ModuleManifest(
    "Lz4ContainerWriter", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "LZ4Block-v1"))),
    Vector(PortSchema("out", FormatByteDomain(1, "L4I1-v1"))),
    Frame, InternallyReserved, Exact, None, Some("Lz4ContainerReader")
  )

  def lz4ContainerReader: ModuleManifest = ModuleManifest(
    "Lz4ContainerReader", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "L4I1-v1"))),
    Vector(
      PortSchema("header", Lz4DecodedHeaderDomain),
      PortSchema("out", FormatByteDomain(1, "LZ4Block-v1"))
    ),
    Frame, InternallyReserved, Structural, None, Some("Lz4ContainerWriter")
  )

  def lz4SimpleIntCompressor(outBytes: Int): ModuleManifest = ModuleManifest(
    "Lz4SimpleIntCompressor", 1,
    Vector(PortSchema("in", ByteDomain(1))),
    Vector(PortSchema("out", FormatByteDomain(outBytes, "L4I1-v1"))),
    Frame, InternallyReserved, Exact, None, Some("Lz4SimpleIntDecompressor")
  )

  def lz4SimpleIntDecompressor(inBytes: Int): ModuleManifest = ModuleManifest(
    "Lz4SimpleIntDecompressor", 1,
    Vector(PortSchema("in", FormatByteDomain(inBytes, "L4I1-v1"))),
    Vector(PortSchema("out", ByteDomain(1))),
    Frame, InternallyReserved, Exact, None, Some("Lz4SimpleIntCompressor")
  )

  def snappyTokenRecordAdapter(
      tokenLiteralBytes: Int,
      maxRecordLiteralBytes: Int
  ): ModuleManifest = ModuleManifest(
    "SnappyTokenRecordAdapter", 1,
    Vector(PortSchema("in", LzTokenDomain(tokenLiteralBytes))),
    Vector(PortSchema("out", SnappyRecordDomain(maxRecordLiteralBytes))),
    Frame, InternallyReserved, Exact, None,
    Some("SnappyRecordTokenExpander")
  )

  def snappyRecordTokenExpander(
      maxRecordLiteralBytes: Int,
      tokenLiteralBytes: Int
  ): ModuleManifest = ModuleManifest(
    "SnappyRecordTokenExpander", 1,
    Vector(PortSchema("in", SnappyRecordDomain(maxRecordLiteralBytes))),
    Vector(PortSchema("out", LzTokenDomain(tokenLiteralBytes))),
    Frame, InternallyReserved, Exact, None,
    Some("SnappyTokenRecordAdapter")
  )

  def snappyRawSerializer(maxLiteralBytes: Int): ModuleManifest = ModuleManifest(
    "SnappyRawSerializer", 1,
    Vector(PortSchema("in", SnappyRecordDomain(maxLiteralBytes))),
    Vector(PortSchema("out", FormatByteDomain(1, "SnappyRaw-v1"))),
    Frame, InternallyReserved, Exact, None, Some("SnappyRawParser")
  )

  def snappyRawParser(maxLiteralBytes: Int): ModuleManifest = ModuleManifest(
    "SnappyRawParser", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "SnappyRaw-v1"))),
    Vector(
      PortSchema("header", SnappyRawHeaderDomain),
      PortSchema("out", SnappyRecordDomain(maxLiteralBytes))
    ),
    Frame, InternallyReserved, Structural, None, Some("SnappyRawSerializer")
  )

  def snappyRawTokenParser(tokenLiteralBytes: Int): ModuleManifest =
    ModuleManifest(
      "SnappyRawTokenParser", 1,
      Vector(PortSchema("in", FormatByteDomain(1, "SnappyRaw-v1"))),
      Vector(
        PortSchema("header", SnappyRawHeaderDomain),
        PortSchema("out", LzTokenDomain(tokenLiteralBytes))
      ),
      Frame, InternallyReserved, Exact, None, None
    )

  def snappyContainerWriter: ModuleManifest = ModuleManifest(
    "SnappyContainerWriter", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "SnappyRaw-v1"))),
    Vector(PortSchema("out", FormatByteDomain(1, "SNI1-v1"))),
    Frame, InternallyReserved, Exact, None, Some("SnappyContainerReader")
  )

  def snappyContainerReader: ModuleManifest = ModuleManifest(
    "SnappyContainerReader", 1,
    Vector(PortSchema("in", FormatByteDomain(1, "SNI1-v1"))),
    Vector(
      PortSchema("header", IntCodecDecodedHeaderDomain),
      PortSchema("out", FormatByteDomain(1, "SnappyRaw-v1"))
    ),
    Frame, InternallyReserved, Structural, None, Some("SnappyContainerWriter")
  )

  def snappySimpleIntCompressor(outBytes: Int): ModuleManifest = ModuleManifest(
    "SnappySimpleIntCompressor", 1,
    Vector(PortSchema("in", ByteDomain(1))),
    Vector(PortSchema("out", FormatByteDomain(outBytes, "SNI1-v1"))),
    Frame, InternallyReserved, Exact, None, Some("SnappySimpleIntDecompressor")
  )

  def snappySimpleIntDecompressor(inBytes: Int): ModuleManifest = ModuleManifest(
    "SnappySimpleIntDecompressor", 1,
    Vector(PortSchema("in", FormatByteDomain(inBytes, "SNI1-v1"))),
    Vector(PortSchema("out", ByteDomain(1))),
    Frame, InternallyReserved, Exact, None, Some("SnappySimpleIntCompressor")
  )

  def denseSideFrameWriter(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      metadataBits: Int = 32
  ): ModuleManifest = ModuleManifest(
    "DenseSideFrameWriter", 1,
    Vector(
      PortSchema("dense", DenseSideDenseDomain(denseBits)),
      PortSchema("side", DenseSideValueDomain(sideBits))
    ),
    Vector(PortSchema("out", DenseSideStoredFrameDomain(
      denseBits, sideBits, maxDenseItems, maxSideItems, metadataBits
    ))),
    Frame, InternallyReserved, Structural, Some(1), Some("DenseSideFrameReader")
  )

  def denseSideFrameReader(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      metadataBits: Int = 32
  ): ModuleManifest = ModuleManifest(
    "DenseSideFrameReader", 1,
    Vector(PortSchema("in", DenseSideStoredFrameDomain(
      denseBits, sideBits, maxDenseItems, maxSideItems, metadataBits
    ))),
    Vector(
      PortSchema("metadata", DenseSideMetadataDomain(
        maxDenseItems, maxSideItems, metadataBits
      )),
      PortSchema("dense", DenseSideDenseDomain(denseBits)),
      PortSchema("side", DenseSideValueDomain(sideBits))
    ),
    Frame, InternallyReserved, Structural,
    Some(maxDenseItems + maxSideItems + 1), Some("DenseSideFrameWriter")
  )

  def denseSideFrameReaderEagerCapture(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      metadataBits: Int = 32
  ): ModuleManifest = ModuleManifest(
    "DenseSideFrameReaderEagerCapture", 1,
    Vector(PortSchema("in", DenseSideStoredFrameDomain(
      denseBits, sideBits, maxDenseItems, maxSideItems, metadataBits
    ))),
    Vector(
      PortSchema("metadata", DenseSideMetadataDomain(
        maxDenseItems, maxSideItems, metadataBits
      )),
      PortSchema("dense", DenseSideDenseDomain(denseBits)),
      PortSchema("side", DenseSideValueDomain(sideBits))
    ),
    Frame, InternallyReserved, Structural,
    Some(maxDenseItems + maxSideItems + 1), Some("DenseSideFrameWriter")
  )

  def denseSideFrameReaderAddressed(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      metadataBits: Int = 32
  ): ModuleManifest = ModuleManifest(
    "DenseSideFrameReaderAddressed", 1,
    Vector(PortSchema("in", DenseSideStoredFrameDomain(
      denseBits, sideBits, maxDenseItems, maxSideItems, metadataBits
    ))),
    Vector(
      PortSchema("metadata", DenseSideMetadataDomain(
        maxDenseItems, maxSideItems, metadataBits
      )),
      PortSchema("dense", DenseSideDenseDomain(denseBits)),
      PortSchema("side", DenseSideValueDomain(sideBits))
    ),
    Frame, InternallyReserved, Structural,
    Some(maxDenseItems + maxSideItems + 1), None
  )

  def denseSideFrameStoreAddressed(
      denseBits: Int,
      sideBits: Int,
      maxDenseItems: Int,
      maxSideItems: Int,
      metadataBits: Int = 32
  ): ModuleManifest = ModuleManifest(
    "DenseSideFrameStoreAddressed", 1,
    Vector(
      PortSchema("denseIn", DenseSideDenseDomain(denseBits)),
      PortSchema("sideIn", DenseSideValueDomain(sideBits))
    ),
    Vector(
      PortSchema("descriptor", DenseSideMetadataDomain(
        maxDenseItems, maxSideItems, metadataBits
      )),
      PortSchema("dense", DenseSideDenseDomain(denseBits)),
      PortSchema("side", DenseSideValueDomain(sideBits))
    ),
    Frame, InternallyReserved, Structural,
    None, None
  )

  def sz3DenseSideFrameWriter(maxSamples: Int): ModuleManifest = ModuleManifest(
    "Sz3DenseSideFrameWriter", 1,
    Vector(
      PortSchema("index", Sz3QuantizationIndexDomain),
      PortSchema("unpredictable", Sz3UnpredictableValueDomain)
    ),
    Vector(PortSchema("out", DenseSideStoredFrameDomain(
      16, 32, maxSamples, maxSamples, 32
    ))),
    Frame, InternallyReserved, Structural, Some(1), Some("Sz3DenseSideFrameReader")
  )

  def sz3DenseSideFrameReader(maxSamples: Int): ModuleManifest = ModuleManifest(
    "Sz3DenseSideFrameReader", 1,
    Vector(PortSchema("in", DenseSideStoredFrameDomain(
      16, 32, maxSamples, maxSamples, 32
    ))),
    Vector(
      PortSchema("metadata", Sz3DenseSideFrameMetadataDomain(maxSamples)),
      PortSchema("index", Sz3QuantizationIndexDomain),
      PortSchema("unpredictable", Sz3UnpredictableValueDomain)
    ),
    Frame, InternallyReserved, Structural,
    Some(2 * maxSamples + 1), Some("Sz3DenseSideFrameWriter")
  )

  def sz3DenseSideFrameStoreSyncMem(
      maxSamples: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3DenseSideFrameStoreSyncMem", 1,
    Vector(
      PortSchema("index", Sz3QuantizationIndexDomain),
      PortSchema("unpredictable", Sz3UnpredictableValueDomain)
    ),
    Vector(
      PortSchema("metadata", Sz3DenseSideFrameMetadataDomain(maxSamples)),
      PortSchema("indexOut", Sz3QuantizationIndexDomain),
      PortSchema("unpredictableOut", Sz3UnpredictableValueDomain)
    ),
    Frame, InternallyReserved, Structural,
    Some(2 * maxSamples + 1), None
  )

  def sz3QuantIndexToEntropySymbol: ModuleManifest = ModuleManifest(
    "Sz3QuantIndexToEntropySymbol", 1,
    Vector(PortSchema("in", Sz3QuantizationIndexDomain)),
    Vector(PortSchema("out", EntropySymbolDomain(16))),
    Stateless, FullyStallable, Exact, Some(1),
    Some("Sz3EntropySymbolToQuantIndex")
  )

  def sz3EntropySymbolToQuantIndex: ModuleManifest = ModuleManifest(
    "Sz3EntropySymbolToQuantIndex", 1,
    Vector(PortSchema("in", EntropySymbolDomain(16))),
    Vector(PortSchema("out", Sz3QuantizationIndexDomain)),
    Stateless, FullyStallable, Exact, Some(1),
    Some("Sz3QuantIndexToEntropySymbol")
  )

  def sz3LinearQuantizer: ModuleManifest = ModuleManifest(
    "Sz3LinearQuantizer", 1,
    Vector(PortSchema("in", Sz3PredictionSampleDomain)),
    Vector(PortSchema("out", Sz3QuantizedSampleDomain)),
    Frame, FullyStallable, AbsoluteErrorBound("positive integral absErrorBound"),
    Some(1), Some("Sz3LinearReconstructor")
  )

  def sz3LinearQuantizerIterative: ModuleManifest = ModuleManifest(
    "Sz3LinearQuantizerIterative", 1,
    Vector(PortSchema("in", Sz3PredictionSampleDomain)),
    Vector(PortSchema("out", Sz3QuantizedSampleDomain)),
    Frame, FullyStallable, AbsoluteErrorBound("positive integral absErrorBound"),
    Some(1), Some("Sz3LinearReconstructor")
  )

  def sz3LinearReconstructor: ModuleManifest = ModuleManifest(
    "Sz3LinearReconstructor", 1,
    Vector(PortSchema("in", Sz3RecoverySampleDomain)),
    Vector(PortSchema("out", SampleDomain(32, 1, signed = true))),
    Frame, FullyStallable, Exact, Some(1), Some("Sz3LinearQuantizer")
  )

  def sz3LinearReconstructorPipelined: ModuleManifest = ModuleManifest(
    "Sz3LinearReconstructorPipelined", 1,
    Vector(PortSchema("in", Sz3RecoverySampleDomain)),
    Vector(PortSchema("out", SampleDomain(32, 1, signed = true))),
    Frame, FullyStallable, Exact, Some(1), Some("Sz3LinearQuantizer")
  )

  def sz3InterpolationPredictor(maxSamples: Int): ModuleManifest = ModuleManifest(
    "Sz3InterpolationPredictor", 1,
    Vector(PortSchema("in", Sz3InterpolationOperandsDomain(maxSamples))),
    Vector(PortSchema("out", Sz3PredictionSampleDomain)),
    Frame, FullyStallable, Exact, Some(1), Some("Sz3InterpolationPredictor")
  )

  def sz3QuantizedSampleSplitter: ModuleManifest = ModuleManifest(
    "Sz3QuantizedSampleSplitter", 1,
    Vector(PortSchema("in", Sz3QuantizedSampleDomain)),
    Vector(
      PortSchema("index", Sz3QuantizationIndexDomain),
      PortSchema("unpredictable", Sz3UnpredictableValueDomain),
      PortSchema("feedback", Sz3ReconstructedFeedbackDomain)
    ),
    Frame, InternallyReserved, Structural, Some(1), Some("Sz3RecoverySampleJoiner")
  )

  def sz3RecoverySampleJoiner: ModuleManifest = ModuleManifest(
    "Sz3RecoverySampleJoiner", 1,
    Vector(
      PortSchema("prediction", Sz3PredictionSampleDomain),
      PortSchema("index", Sz3QuantizationIndexDomain),
      PortSchema("unpredictable", Sz3UnpredictableValueDomain)
    ),
    Vector(PortSchema("out", Sz3RecoverySampleDomain)),
    Frame, FullyStallable, Structural, Some(1), Some("Sz3QuantizedSampleSplitter")
  )

  def sz3InterpolationScheduler(maxSamples: Int): ModuleManifest = ModuleManifest(
    "Sz3InterpolationScheduler", 1,
    Vector.empty,
    Vector(PortSchema("out", Sz3InterpolationVisitDomain(maxSamples))),
    Frame, InternallyReserved, Structural, Some(1), Some("Sz3InterpolationScheduler")
  )

  def sz3ReconstructedValueBuffer(maxSamples: Int): ModuleManifest = ModuleManifest(
    "Sz3ReconstructedValueBuffer", 1,
    Vector(
      PortSchema("load", SampleDomain(32, 1, signed = true)),
      PortSchema("visit", Sz3InterpolationVisitDomain(maxSamples)),
      PortSchema("write", Sz3ReconstructedWriteDomain(maxSamples))
    ),
    Vector(PortSchema("out", Sz3InterpolationOperandsDomain(maxSamples))),
    Frame, InternallyReserved, Structural, Some(1), None
  )

  def sz3ReconstructedValueBufferSyncMem(
      maxSamples: Int
  ): ModuleManifest = ModuleManifest(
    "Sz3ReconstructedValueBufferSyncMem", 1,
    Vector(
      PortSchema("load", SampleDomain(32, 1, signed = true)),
      PortSchema("visit", Sz3InterpolationVisitDomain(maxSamples)),
      PortSchema("write", Sz3ReconstructedWriteDomain(maxSamples))
    ),
    Vector(PortSchema("out", Sz3InterpolationOperandsDomain(maxSamples))),
    Frame, InternallyReserved, Structural, Some(1), None
  )

  def sz3VisitFeedbackAdapter(maxSamples: Int): ModuleManifest = ModuleManifest(
    "Sz3VisitFeedbackAdapter", 1,
    Vector(
      PortSchema("in", Sz3InterpolationOperandsDomain(maxSamples)),
      PortSchema("feedback", Sz3ReconstructedFeedbackDomain)
    ),
    Vector(
      PortSchema("operands", Sz3InterpolationOperandsDomain(maxSamples)),
      PortSchema("write", Sz3ReconstructedWriteDomain(maxSamples))
    ),
    Frame, InternallyReserved, Structural, Some(1), Some("Sz3VisitFeedbackAdapter")
  )

  def sz3DecodedFrameReorderBuffer(maxSamples: Int): ModuleManifest = ModuleManifest(
    "Sz3DecodedFrameReorderBuffer", 1,
    Vector(PortSchema("commit", Sz3ReconstructedWriteDomain(maxSamples))),
    Vector(PortSchema("out", SampleDomain(32, 1, signed = true))),
    Frame, InternallyReserved, Exact, Some(1), None
  )

  def sz3TraversalCompressor(maxSamples: Int): ModuleManifest = ModuleManifest(
    "Sz3TraversalCompressor", 1,
    Vector(PortSchema("in", SampleDomain(32, 1, signed = true))),
    Vector(
      PortSchema("index", Sz3QuantizationIndexDomain),
      PortSchema("unpredictable", Sz3UnpredictableValueDomain)
    ),
    Frame, InternallyReserved,
    AbsoluteErrorBound("positive integral absErrorBound"),
    Some(1), Some("Sz3TraversalDecompressor")
  )

  def sz3TraversalDecompressor(maxSamples: Int): ModuleManifest = ModuleManifest(
    "Sz3TraversalDecompressor", 1,
    Vector(
      PortSchema("index", Sz3QuantizationIndexDomain),
      PortSchema("unpredictable", Sz3UnpredictableValueDomain)
    ),
    Vector(PortSchema("out", SampleDomain(32, 1, signed = true))),
    Frame, InternallyReserved,
    Exact,
    Some(1), Some("Sz3TraversalCompressor")
  )

}
