/*
 * ReMoZ | manifest | Sz3Binary32TraversalContracts
 *
 * Native contracts for the typed sample-level SZ3 binary32 traversal pair.
 * - Methods: config, compressor, decompressor.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Native contracts for the typed sample-level SZ3 binary32 traversal pair. */
object Sz3Binary32TraversalContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.sz3.binary32-traversal-compressor"
  )
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.sz3.binary32-traversal-decompressor"
  )
  val configSchema = "modularhwcomp.record.sz3-binary32-traversal-config"
  val indexSchema = "modularhwcomp.record.sz3-quantization-index"
  val unpredictableSchema = "modularhwcomp.record.sz3-binary32-unpredictable"

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameConfig = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val frameResult = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val sideData = PortSemantics(
    PortRole.Sideband,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Beat,
    OrderingSemantics.InOrder
  )

  private def requireCapacity(maxSamples: Int): Int = {
    require(maxSamples >= 2 && maxSamples <= 4096,
      "SZ3 binary32 traversal capacity must be in [2,4096]")
    maxSamples
  }

  def config(maxSamples: Int): PayloadType.NumericRecord = {
    requireCapacity(maxSamples)
    PayloadType.NumericRecord(
      configSchema,
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField(
          "sample_count",
          ScalarFormat.UInt(math.max(1, 32 - Integer.numberOfLeadingZeros(
            maxSamples)))
        ),
        NumericRecordField("error_bound_bits", ScalarFormat.binary32)
      )
    )
  }

  val sample: PayloadType.Scalar = PayloadType.Scalar(
    ScalarFormat.binary32,
    lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat
  )
  val index: PayloadType.NumericRecord = PayloadType.NumericRecord(
    indexSchema,
    Vector(
      NumericRecordField("quant_index", ScalarFormat.UInt(16)),
      NumericRecordField("frame_start", ScalarFormat.UInt(1)),
      NumericRecordField("frame_end", ScalarFormat.UInt(1))
    )
  )
  val unpredictable: PayloadType.NumericRecord = PayloadType.NumericRecord(
    unpredictableSchema,
    Vector(NumericRecordField("value", ScalarFormat.binary32))
  )
  private val compressorResult = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "2"))
  )
  private val decompressorResult = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "1"))
  )

  private val numericPolicy = NumericOperationPolicy(
    rounding = RoundingMode.NearestTiesEven,
    nan = NaNPolicy.PreservePayload,
    infinity = InfinityPolicy.Preserve,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
    overflow = OverflowPolicy.Reject,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.binary32,
    errorGuarantee = ErrorGuarantee.Absolute,
    errorBoundSource = Some(ErrorBoundSource.ConfigurationField(
      configSchema,
      "error_bound_bits"
    )),
    rejectEnforcement = Some(RejectEnforcement(
      statusOutput = Some("result")
    )),
    inputDomains = Vector(ScopedNumericInputDomain(
      NumericFieldReference("cfg", "error_bound_bits"),
      NumericInputDomain.PositiveFiniteNonzero
    ))
  )

  private def parameters(maxSamples: Int): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "arithmetic-profile" -> "sz3-binary32-linear-one-dimensional",
      "format" -> ScalarFormat.binary32.canonicalName,
      "max-samples" -> requireCapacity(maxSamples).toString,
      "quantization-radius" -> "32768",
      "raw-escape-index" -> "0",
      "traversal" -> "anchor-free-1d-interpolation"
    )

  def compressor(maxSamples: Int = 64): ModuleContract = ModuleContract(
    identity = compressorIdentity,
    displayName = "Typed SZ3 binary32 sample-level traversal compressor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, config(maxSamples), frameConfig,
        "one frame-scoped positive finite nonzero binary32 absolute-error bound " +
          "and a source count in [1,max-samples]"),
      PortContract("in", PortDirection.Input, sample, frameData,
        "one ordered binary32 stored-pattern sample per beat; all IEEE encodings " +
          "are accepted and nonfinite values use exact raw escape storage"),
      PortContract("index", PortDirection.Output, index, frameData,
        "one UInt16 SZ3 quantization index per source sample in interpolation " +
          "visit order; index zero requests one ordered raw side value"),
      PortContract("unpredictable", PortDirection.Output, unpredictable, sideData,
        "one exact binary32 stored pattern only for each index-zero visit"),
      PortContract("result", PortDirection.Output, compressorResult, frameResult,
        "one durable frame completion reporting source, dense-index, and raw-side counts")
    ),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.AbsoluteErrorBound(
      "each finite reconstruction is exactly proved within configured E; raw escapes preserve bits"
    ),
    maxOutputPerInput = Some(2),
    inverse = Some(decompressorIdentity),
    reuseScope = ReuseScope.PipelineRecipe("sz3"),
    elaborationParameters = parameters(maxSamples),
    numericOperationPolicy = Some(numericPolicy)
  )

  def decompressor(maxSamples: Int = 64): ModuleContract = ModuleContract(
    identity = decompressorIdentity,
    displayName = "Typed SZ3 binary32 sample-level traversal decompressor",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.QuantizationTransform,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract("cfg", PortDirection.Input, config(maxSamples), frameConfig,
        "the same frame-scoped binary32 E and source count used by the matched forward traversal"),
      PortContract("index", PortDirection.Input, index, frameData,
        "one dense index per reconstructed sample in the exact interpolation visit order"),
      PortContract("unpredictable", PortDirection.Input, unpredictable, sideData,
        "ordered exact stored patterns consumed only by index-zero visits"),
      PortContract("out", PortDirection.Output, sample, frameData,
        "one reconstructed binary32 stored pattern per beat in original source order after traversal commit"),
      PortContract("result", PortDirection.Output, decompressorResult, frameResult,
        "one durable frame completion; success requires exact dense extent and marker agreement")
    ),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.AbsoluteErrorBound(
      "for legal streams from the matched forward traversal under the same frame and E"
    ),
    maxOutputPerInput = Some(1),
    inverse = Some(compressorIdentity),
    reuseScope = ReuseScope.PipelineRecipe("sz3"),
    elaborationParameters = parameters(maxSamples),
    numericOperationPolicy = Some(numericPolicy)
  )
}

/** Direct dense/sparse data edges of the typed traversal round trip. */
object Sz3Binary32TraversalInstanceGraphs {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sz3-binary32-traversal-round-trip"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def roundTrip(
      maxSamples: Int = 64
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forward = entry(
      "compressor",
      Sz3Binary32TraversalContracts.compressor(maxSamples)
    )
    val inverse = entry(
      "decompressor",
      Sz3Binary32TraversalContracts.decompressor(maxSamples)
    )
    ModuleInstanceGraph.build(
      identity,
      Vector(forward, inverse),
      Vector(
        ModuleInstanceEdge(forward.identity, "index", inverse.identity, "index"),
        ModuleInstanceEdge(
          forward.identity,
          "unpredictable",
          inverse.identity,
          "unpredictable"
        )
      )
    )
  }
}
