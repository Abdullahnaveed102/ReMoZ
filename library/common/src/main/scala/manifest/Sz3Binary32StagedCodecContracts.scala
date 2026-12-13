/*
 * ReMoZ | manifest | Sz3Binary32StagedCodecContracts
 *
 * Native contracts for the complete numeric IEEE-binary32 SZ3 staged pair.
 * - Methods: compressionConfig, encodedInfo, decodedInfo.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Native contracts for the complete numeric IEEE-binary32 SZ3 staged pair.
  *
  * The byte format is the project's bounded pre-Zstd SZ3 record, not an
  * interoperable external `.sz` file.  Binding binary32 in the format identity
  * prevents its raw 32-bit escape words from being connected to the integer
  * interpretation of the otherwise identical physical record.
  */
object Sz3Binary32StagedCodecContracts {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.sz3.binary32-sample-to-staged-compressor"
  )
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.sz3.binary32-staged-to-sample-decompressor"
  )
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sz3-binary32-staged-round-trip"
  )

  val formatIdentity: String =
    "modularhwcomp.format.sz3-pre-zstd-staged-binary32"
  val configSchema: String =
    "modularhwcomp.record.sz3-binary32-staged-compression-config"
  val encodedInfoSchema: String =
    "modularhwcomp.record.sz3-binary32-staged-frame-info"
  val decodedInfoSchema: String =
    "modularhwcomp.record.sz3-binary32-decoded-staged-frame-info"

  private val frameConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameResult = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val sample = PayloadType.Scalar(
    ScalarFormat.binary32,
    lanes = 1,
    envelope = ScalarEnvelope.FramedSampleBeat
  )
  private val stagedBytes = PayloadType.Bytes(
    bytesPerBeat = 1,
    formatIdentity = Some(formatIdentity)
  )
  private val result = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "1"))
  )

  private def countBits(maximum: Int): Int =
    math.max(1, 32 - Integer.numberOfLeadingZeros(maximum))

  private def maximumProducedBytes(
      maxSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): Int = {
    val maxEntropyBytes = (maxSamples * maxCodeBits + 7) / 8
    val maxTreeBytes = 13 + 7 * (2 * maxCodeEntries - 1)
    65 + 4 * maxSamples + maxTreeBytes + 16 + maxEntropyBytes
  }

  private def validate(
      maxSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      maxStagedBytes: Int,
      moduleId: Int,
      forward: Boolean
  ): Unit = {
    require(maxSamples >= 2 && maxSamples <= 4096,
      "SZ3 staged sample capacity must be in [2,4096]")
    require(maxCodeEntries >= 1 && maxCodeEntries <= maxSamples &&
      maxCodeEntries <= 128,
      "SZ3 staged code-entry capacity must be in [1,min(maxSamples,128)]")
    require(maxCodeBits >= math.max(1, maxCodeEntries - 1),
      "selected SZ3 staged tree path needs maxCodeBits >= maxCodeEntries-1")
    if (forward)
      require(maxStagedBytes >= maximumProducedBytes(
        maxSamples, maxCodeEntries, maxCodeBits),
        "forward staged capacity must cover the exact worst-case record")
    else require(maxStagedBytes >= 102,
      "inverse staged capacity must satisfy the implemented parser minimum")
    require(moduleId >= 0 && moduleId < (1 << 16),
      "moduleId must fit UInt16")
  }

  def compressionConfig(maxSamples: Int): PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      configSchema,
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField(
          "sample_count", ScalarFormat.UInt(countBits(maxSamples))),
        NumericRecordField("error_bound_bits", ScalarFormat.binary32)
      )
    )

  def encodedInfo(
      maxSamples: Int,
      maxStagedBytes: Int
  ): PayloadType.NumericRecord = PayloadType.NumericRecord(
    encodedInfoSchema,
    Vector(
      NumericRecordField("frame_id", ScalarFormat.UInt(16)),
      NumericRecordField(
        "sample_count", ScalarFormat.UInt(countBits(maxSamples))),
      NumericRecordField(
        "staged_byte_count", ScalarFormat.UInt(countBits(maxStagedBytes)))
    )
  )

  def decodedInfo(maxSamples: Int): PayloadType.NumericRecord =
    PayloadType.NumericRecord(
      decodedInfoSchema,
      Vector(
        NumericRecordField("frame_id", ScalarFormat.UInt(16)),
        NumericRecordField(
          "sample_count", ScalarFormat.UInt(countBits(maxSamples))),
        NumericRecordField("error_bound_bits", ScalarFormat.binary32)
      )
    )

  def readConfig(maxStagedBytes: Int): PayloadType.Record =
    PayloadType.Record(
      "modularhwcomp.record.sz3-staged-payload-read-config",
      Vector(
        RecordParameterBinding("frame-id-bits", "16"),
        RecordParameterBinding(
          "staged-byte-count-bits", countBits(maxStagedBytes).toString)
      )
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
      statusOutput = Some("result"),
      fallback = Some(RejectFallback(
        "out",
        "modularhwcomp.fallback.sz3-exact-raw-staged-escape"
      ))
    )),
    inputDomains = Vector(ScopedNumericInputDomain(
      NumericFieldReference("cfg", "error_bound_bits"),
      NumericInputDomain.PositiveFiniteNonzero
    ))
  )

  private def parameters(
      maxSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      maxStagedBytes: Int,
      moduleId: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "arithmetic-profile" -> "numeric-ieee-binary32",
      "format" -> ScalarFormat.binary32.canonicalName,
      "format-boundary" -> formatIdentity,
      "max-code-bits" -> maxCodeBits.toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "max-samples" -> maxSamples.toString,
      "max-staged-bytes" -> maxStagedBytes.toString,
      "module-id" -> moduleId.toString,
      "raw-escape-word-bits" -> "32",
      "staged-byte-lanes" -> "1",
      "traversal" -> "anchor-free-1d-interpolation"
    )

  def compressor(
      maxSamples: Int = 64,
      maxCodeEntries: Int = 16,
      maxCodeBits: Int = 16,
      maxStagedBytes: Int = 8192,
      moduleId: Int = 482
  ): ModuleContract = {
    validate(maxSamples, maxCodeEntries, maxCodeBits, maxStagedBytes,
      moduleId, forward = true)
    ModuleContract(
      identity = compressorIdentity,
      displayName = "Complete binary32 SZ3 pre-Zstd staged compressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract("cfg", PortDirection.Input,
          compressionConfig(maxSamples), frameConfiguration,
          "one positive finite nonzero binary32 absolute-error bound and an " +
            "exact source count in [1,max-samples]"),
        PortContract("in", PortDirection.Input, sample, frameData,
          "exactly sample_count ordered binary32 stored-pattern samples, one " +
            "active lane per beat with exact whole-frame markers; nonfinite and " +
            "unpredictable values use exact raw 32-bit escapes"),
        PortContract("info", PortDirection.Output,
          encodedInfo(maxSamples, maxStagedBytes), frameMetadata,
          "count-before-byte metadata released before the first staged byte"),
        PortContract("out", PortDirection.Output, stagedBytes, frameData,
          "one project-local pre-Zstd staged byte per beat: fixed descriptor, " +
            "raw binary32 escape words, serialized sparse Huffman tree, entropy " +
            "payload, and dense-index metadata; this is not an external SZ3 file"),
        PortContract("result", PortDirection.Output, result, frameResult,
          "one stable terminal result with exact source and staged-byte accounting")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound(
        "every finite numeric reconstruction is proved within cfg.error_bound_bits; raw escapes preserve exact stored bits"
      ),
      maxOutputPerInput = None,
      inverse = Some(decompressorIdentity),
      reuseScope = ReuseScope.FormatBoundary(
        "sz3-pre-zstd-staged-binary32"),
      elaborationParameters = parameters(
        maxSamples, maxCodeEntries, maxCodeBits, maxStagedBytes, moduleId),
      numericOperationPolicy = Some(numericPolicy)
    )
  }

  def decompressor(
      maxSamples: Int = 64,
      maxCodeEntries: Int = 16,
      maxCodeBits: Int = 16,
      maxStagedBytes: Int = 8192,
      moduleId: Int = 483
  ): ModuleContract = {
    validate(maxSamples, maxCodeEntries, maxCodeBits, maxStagedBytes,
      moduleId, forward = false)
    ModuleContract(
      identity = decompressorIdentity,
      displayName = "Complete binary32 SZ3 pre-Zstd staged decompressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract("cfg", PortDirection.Input,
          readConfig(maxStagedBytes), frameConfiguration,
          "one frame identifier and exact staged-byte count in [1,max-staged-bytes]"),
        PortContract("in", PortDirection.Input, stagedBytes, frameData,
          "exactly the declared project-local binary32 staged record, one byte " +
            "per beat with exact whole-frame markers"),
        PortContract("info", PortDirection.Output,
          decodedInfo(maxSamples), frameMetadata,
          "validated frame identifier, sample count, and an error bound whose " +
            "binary64 descriptor value narrows exactly to positive binary32"),
        PortContract("out", PortDirection.Output, sample, frameData,
          "one reconstructed binary32 stored pattern per beat in original source " +
            "order; no metadata or sample is released before complete staged validation"),
        PortContract("result", PortDirection.Output, result, frameResult,
          "one stable terminal result with exact accepted-byte and reconstructed-sample accounting")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = Some(compressorIdentity),
      reuseScope = ReuseScope.FormatBoundary(
        "sz3-pre-zstd-staged-binary32"),
      elaborationParameters = parameters(
        maxSamples, maxCodeEntries, maxCodeBits, maxStagedBytes, moduleId),
      numericOperationPolicy = None
    )
  }
}

/** The only direct pair edge is the typed staged byte stream. */
object Sz3Binary32StagedCodecInstanceGraphs {
  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def roundTrip(
      maxSamples: Int = 64,
      maxCodeEntries: Int = 16,
      maxCodeBits: Int = 16,
      maxStagedBytes: Int = 8192,
      compressorModuleId: Int = 482,
      decompressorModuleId: Int = 483
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val compressor = entry(
      "compressor",
      Sz3Binary32StagedCodecContracts.compressor(
        maxSamples, maxCodeEntries, maxCodeBits, maxStagedBytes,
        compressorModuleId)
    )
    val decompressor = entry(
      "decompressor",
      Sz3Binary32StagedCodecContracts.decompressor(
        maxSamples, maxCodeEntries, maxCodeBits, maxStagedBytes,
        decompressorModuleId)
    )
    ModuleInstanceGraph.build(
      Sz3Binary32StagedCodecContracts.roundTripIdentity,
      Vector(compressor, decompressor),
      Vector(ModuleInstanceEdge(
        compressor.identity, "out", decompressor.identity, "in"))
    )
  }
}
