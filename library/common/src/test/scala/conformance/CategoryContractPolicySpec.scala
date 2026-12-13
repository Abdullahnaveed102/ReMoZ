/*
 * ReMoZ | conformance | CategoryContractPolicySpec
 *
 * - Accept a representative native contract in every category.
 * - Reject a category-specific violation in every category.
 */

package modularhwcomp.conformance

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{
  CorrectnessClass,
  FormatByteDomain,
  IntegerArithmeticContracts,
  ScalarFormatTransportContracts,
  ModuleManifest,
  PortSchema,
  ReuseScope,
  SampleDomain,
  StallBehavior,
  StateScope
}
import modularhwcomp.manifest.registry.RegistryEntry
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class CategoryContractPolicySpec extends AnyFlatSpec {
  behavior of "CategoryContractPolicy"

  private val beatData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Beat,
    OrderingSemantics.InOrder
  )
  private val blockData = beatData.copy(boundary = BoundarySemantics.Block)
  private val frameData = beatData.copy(boundary = BoundarySemantics.Frame)
  private val addressedData = beatData.copy(
    boundary = BoundarySemantics.Addressed,
    ordering = OrderingSemantics.ExplicitAddress
  )

  private def port(
      name: String,
      direction: PortDirection,
      payload: PayloadType,
      semantics: PortSemantics
  ): PortContract =
    PortContract(name, direction, payload, semantics, s"$name policy test port")

  private def contract(
      category: ModuleCategory,
      profile: InterfaceProfile,
      ports: Vector[PortContract],
      state: StateScope = StateScope.Stateless,
      numericOperationPolicy: Option[NumericOperationPolicy] = None,
      schema: SchemaDescriptor = ContractSchema.moduleContract
  ): ModuleContract =
    ModuleContract(
      identity = ModuleIdentity.requireValid(
        s"example.policy.${category.id}"
      ),
      displayName = s"${category.id} policy example",
      schema = schema,
      contractRevision = SchemaRevision(1, 0),
      category = category,
      interfaceProfile = profile,
      ports = ports,
      stateScope = state,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      numericOperationPolicy = numericOperationPolicy
    )

  private val scalar = PayloadType.Scalar(ScalarFormat.UInt(16))
  private val scalarBlock = PayloadType.Block(ScalarFormat.UInt(16), 32)
  private val record = PayloadType.Record("example.policy.record")
  private val bits = PayloadType.Bits(1, BitOrder.LeastSignificantFirst)
  private val exactBytes =
    PayloadType.Bytes(1, Some("example.format.encoded-frame"))
  private val fullNumericPolicy = NumericOperationPolicy(
    rounding = RoundingMode.NearestTiesEven,
    nan = NaNPolicy.IeeePropagate,
    infinity = InfinityPolicy.IeeePropagate,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.ToInfinity,
    comparison = ComparisonPolicy.IeeePartialOrder,
    intermediateFormat = ScalarFormat.binary32,
    errorGuarantee = ErrorGuarantee.Ulp,
    errorBoundSource = Some(
      ErrorBoundSource.ConstantRational(BigInt(1), BigInt(2))
    )
  )


  private val positive: Vector[(String, ModuleContract)] = Vector(
    "interface adapter" -> contract(
      ModuleCategory.InterfaceAdapter,
      InterfaceProfile.BeatTransform,
      Vector(
        port("in", PortDirection.Input, scalar, beatData),
        port("out", PortDirection.Output, scalar, beatData)
      )
    ),
    "protocol controller" -> contract(
      ModuleCategory.ProtocolController,
      InterfaceProfile.ProtocolControl,
      Vector(
        port(
          "command",
          PortDirection.Input,
          record,
          beatData.copy(
            role = PortRole.Configuration,
            boundary = BoundarySemantics.Configuration
          )
        ),
        port(
          "result",
          PortDirection.Output,
          record,
          beatData.copy(role = PortRole.Status)
        )
      )
    ),
    "storage" -> contract(
      ModuleCategory.StorageBuffering,
      InterfaceProfile.AddressedStore,
      Vector(
        port("write", PortDirection.Input, scalar, addressedData),
        port("read", PortDirection.Output, scalar, addressedData)
      ),
      StateScope.Frame
    ),
    "block scheduler" -> contract(
      ModuleCategory.BlockScheduling,
      InterfaceProfile.BlockTransform,
      Vector(
        port("in", PortDirection.Input, scalarBlock, blockData),
        port("out", PortDirection.Output, scalarBlock, blockData)
      ),
      StateScope.Block
    ),
    "quantizer" -> contract(
      ModuleCategory.QuantizationTransform,
      InterfaceProfile.BeatTransform,
      Vector(
        port("in", PortDirection.Input, scalar, beatData),
        port("out", PortDirection.Output, scalar, beatData)
      )
    ),
    "predictor" -> contract(
      ModuleCategory.PredictionStatistics,
      InterfaceProfile.BeatTransform,
      Vector(
        port("in", PortDirection.Input, scalar, beatData),
        port(
          "statistics",
          PortDirection.Output,
          record,
          beatData.copy(role = PortRole.Metadata)
        )
      )
    ),
    "entropy coder" -> contract(
      ModuleCategory.BitstreamEntropy,
      InterfaceProfile.BeatTransform,
      Vector(
        port("in", PortDirection.Input, scalar, beatData),
        port("out", PortDirection.Output, bits, beatData)
      )
    ),
    "format encapsulator" -> contract(
      ModuleCategory.FormatEncapsulation,
      InterfaceProfile.FormatBoundary,
      Vector(
        port("in", PortDirection.Input, scalar, frameData),
        port("out", PortDirection.Output, exactBytes, frameData)
      ),
      StateScope.Frame
    )
  )

  it should "accept a representative native contract in every category" in {
    assert(positive.map(_._2.category).toSet == ModuleCategory.all.toSet)
    positive.foreach { case (label, candidate) =>
      assert(
        CategoryContractPolicy.validate(candidate).isEmpty,
        s"$label: ${CategoryContractPolicy.validate(candidate)}"
      )
    }
  }

  it should "reject a category-specific violation in every category" in {
    val byCategory = positive.map { case (_, value) => value.category -> value }.toMap
    val invalid = Vector(
      byCategory(ModuleCategory.InterfaceAdapter).copy(
        interfaceProfile = InterfaceProfile.ProtocolControl
      ) -> "category-profile",
      byCategory(ModuleCategory.ProtocolController).copy(
        interfaceProfile = InterfaceProfile.BeatTransform
      ) -> "category-profile",
      byCategory(ModuleCategory.StorageBuffering).copy(
        stateScope = StateScope.Stateless
      ) -> "category-storage-state",
      byCategory(ModuleCategory.BlockScheduling).copy(
        interfaceProfile = InterfaceProfile.FrameTransform,
        ports = byCategory(ModuleCategory.BlockScheduling).ports.map(port =>
          port.copy(
            payload = scalar,
            semantics = port.semantics.copy(boundary = BoundarySemantics.Frame)
          )
        )
      ) -> "category-block-semantics",
      byCategory(ModuleCategory.QuantizationTransform).copy(
        ports = byCategory(ModuleCategory.QuantizationTransform).ports.map(port =>
          if (port.direction == PortDirection.Output)
            port.copy(payload = PayloadType.Bytes(1, None))
          else port
        )
      ) -> "category-numeric-payload",
      byCategory(ModuleCategory.PredictionStatistics).copy(
        ports = byCategory(ModuleCategory.PredictionStatistics).ports.map(port =>
          if (port.direction == PortDirection.Output)
            port.copy(semantics = port.semantics.copy(role = PortRole.Configuration))
          else port
        )
      ) -> "category-statistics-output",
      byCategory(ModuleCategory.BitstreamEntropy).copy(
        ports = byCategory(ModuleCategory.BitstreamEntropy).ports.map(port =>
          if (port.direction == PortDirection.Output)
            port.copy(semantics = port.semantics.copy(role = PortRole.Metadata))
          else port
        )
      ) -> "category-data-flow",
      byCategory(ModuleCategory.FormatEncapsulation).copy(
        ports = byCategory(ModuleCategory.FormatEncapsulation).ports.map(port =>
          if (port.direction == PortDirection.Output)
            port.copy(payload = PayloadType.Bytes(1, None))
          else port
        )
      ) -> "category-format-identity"
    )

    assert(invalid.size == ModuleCategory.all.size)
    invalid.foreach { case (candidate, expectedCode) =>
      assert(
        CategoryContractPolicy.validate(candidate).exists(_.code == expectedCode),
        s"${candidate.category.id} did not report $expectedCode"
      )
    }
  }
  it should "reject native floating and fixed arithmetic without a policy" in {
    val mixedRecord = PayloadType.NumericRecord(
      "example.policy.mixed-record",
      Vector(
        NumericRecordField("floating_value", ScalarFormat.binary32),
        NumericRecordField(
          "fixed_value",
          ScalarFormat.Fixed(totalBits = 16, fractionBits = 8, signed = true)
        )
      )
    )
    val candidates = Vector(
      "ieee" -> contract(
        ModuleCategory.QuantizationTransform,
        InterfaceProfile.BeatTransform,
        Vector(
          port(
            "in",
            PortDirection.Input,
            PayloadType.Scalar(ScalarFormat.binary16),
            beatData
          ),
          port(
            "out",
            PortDirection.Output,
            PayloadType.Scalar(ScalarFormat.binary16),
            beatData
          )
        )
      ),
      "bfloat16" -> contract(
        ModuleCategory.QuantizationTransform,
        InterfaceProfile.BeatTransform,
        Vector(
          port(
            "in",
            PortDirection.Input,
            PayloadType.Scalar(ScalarFormat.BFloat16),
            beatData
          ),
          port(
            "out",
            PortDirection.Output,
            PayloadType.Scalar(ScalarFormat.BFloat16),
            beatData
          )
        )
      ),
      "recursive numeric record" -> contract(
        ModuleCategory.PredictionStatistics,
        InterfaceProfile.BeatTransform,
        Vector(
          port("in", PortDirection.Input, mixedRecord, beatData),
          port("out", PortDirection.Output, mixedRecord, beatData)
        )
      )
    )

    candidates.foreach { case (label, candidate) =>
      assert(
        CategoryContractPolicy.validate(candidate).map(_.code) ==
          Vector("numeric-operation-policy-required"),
        label
      )
    }
  }

  it should "accept the same arithmetic contract with a complete policy" in {
    val payload = PayloadType.Block(ScalarFormat.binary16, maxElements = 32)
    val candidate = contract(
      ModuleCategory.QuantizationTransform,
      InterfaceProfile.BlockTransform,
      Vector(
        port("in", PortDirection.Input, payload, blockData),
        port("out", PortDirection.Output, payload, blockData)
      ),
      numericOperationPolicy = Some(fullNumericPolicy)
    )

    assert(CategoryContractPolicy.validate(candidate).isEmpty)
  }

  it should "allow binary16 storage and stored-bit transport without a policy" in {
    val payload = PayloadType.Scalar(ScalarFormat.binary16)
    val storage = contract(
      ModuleCategory.StorageBuffering,
      InterfaceProfile.BeatTransform,
      Vector(
        port("in", PortDirection.Input, payload, beatData),
        port("out", PortDirection.Output, payload, beatData)
      ),
      state = StateScope.Frame
    )
    val contracts = Vector(
      storage,
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16),
      ScalarFormatTransportContracts.parser(ScalarFormat.binary16)
    )

    contracts.foreach { candidate =>
      assert(candidate.numericOperationPolicy.isEmpty)
      assert(CategoryContractPolicy.validate(candidate).isEmpty)
    }
  }

  it should "reject a policy when no data port has numeric semantics" in {
    val bytes = PayloadType.Bytes(1, None)
    val candidate = contract(
      ModuleCategory.InterfaceAdapter,
      InterfaceProfile.BeatTransform,
      Vector(
        port("in", PortDirection.Input, bytes, beatData),
        port("out", PortDirection.Output, bytes, beatData)
      ),
      numericOperationPolicy = Some(fullNumericPolicy)
    )

    assert(
      CategoryContractPolicy.validate(candidate).map(_.code) ==
        Vector("numeric-operation-policy-without-numeric-data")
    )
  }

  it should "leave current integer arithmetic contracts policy-free and valid" in {
    val contracts = Vector(
      IntegerArithmeticContracts.iterativeUnsignedDivider(width = 8),
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(
        dividendBits = 16,
        divisorBits = 8,
        quotientBitsPerCycle = 2
      )
    )

    contracts.foreach { candidate =>
      assert(candidate.numericOperationPolicy.isEmpty)
      assert(CategoryContractPolicy.validate(candidate).isEmpty)
    }
  }


  it should "validate fixed-point predicate semantics and their exact output" in {
    val fixedFormat = ScalarFormat.Fixed(16, 8, signed = true)
    val fixedPolicy = NumericOperationPolicy(
      rounding = RoundingMode.Exact,
      nan = NaNPolicy.NotApplicable,
      infinity = InfinityPolicy.NotApplicable,
      subnormal = SubnormalPolicy.NotApplicable,
      signedZero = SignedZeroPolicy.NotApplicable,
      overflow = OverflowPolicy.NotApplicable,
      comparison = ComparisonPolicy.DecodedNumericOrder,
      intermediateFormat = fixedFormat,
      errorGuarantee = ErrorGuarantee.PredicateExact
    )
    val candidate = contract(
      ModuleCategory.PredictionStatistics,
      InterfaceProfile.BeatTransform,
      Vector(
        port("in", PortDirection.Input, PayloadType.Scalar(fixedFormat), beatData),
        port("predicate", PortDirection.Output, bits, beatData)
      ),
      numericOperationPolicy = Some(fixedPolicy)
    )

    assert(CategoryContractPolicy.validate(candidate).isEmpty)
    assert(
      CategoryContractPolicy.validate(
        candidate.copy(correctness = CorrectnessClass.Structural)
      ).exists(_.code == "numeric-predicate-exact-correctness")
    )
    val numericOutput = candidate.copy(ports = candidate.ports.map { port =>
      if (port.direction == PortDirection.Output)
        port.copy(payload = PayloadType.Scalar(ScalarFormat.UInt(1)))
      else port
    })
    assert(
      CategoryContractPolicy.validate(numericOutput)
        .exists(_.code == "numeric-predicate-exact-output")
    )
    Vector[ComparisonPolicy](
      ComparisonPolicy.StoredBitOrder,
      ComparisonPolicy.IeeePartialOrder,
      ComparisonPolicy.IeeeTotalOrder
    ).foreach { comparison =>
      val invalid = candidate.copy(
        numericOperationPolicy = Some(fixedPolicy.copy(comparison = comparison))
      )
      assert(
        CategoryContractPolicy.validate(invalid)
          .exists(_.code == "numeric-comparison-policy-domain"),
        comparison.id
      )
    }
    val fixedValueOutput = candidate.copy(
      ports = candidate.ports.map { port =>
        if (port.direction == PortDirection.Output)
          port.copy(payload = PayloadType.Scalar(fixedFormat))
        else port
      },
      numericOperationPolicy = Some(fixedPolicy.copy(
        comparison = ComparisonPolicy.StoredBitOrder,
        errorGuarantee = ErrorGuarantee.ExactBits
      ))
    )
    assert(
      CategoryContractPolicy.validate(fixedValueOutput)
        .exists(_.code == "numeric-comparison-policy-domain")
    )
  }

  it should "validate destination-referenced correct binary32 rounding without an infinity ULP claim" in {
    val request = PayloadType.NumericRecord(
      "example.policy.signed-dyadic-request",
      Vector(
        NumericRecordField("coefficient", ScalarFormat.SInt(64)),
        NumericRecordField("scale", ScalarFormat.SInt(9))
      )
    )
    val result = PayloadType.NumericRecord(
      "example.policy.binary32-rne-result",
      Vector(
        NumericRecordField("stored_bits", ScalarFormat.binary32),
        NumericRecordField("classification", ScalarFormat.UInt(2))
      )
    )
    val destination = NumericFieldReference("out", "stored_bits")
    val rnePolicy = NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.NotApplicable,
      infinity = InfinityPolicy.NotApplicable,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.ResultSignCanonicalExactZeroPositive,
      overflow = OverflowPolicy.ToInfinity,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.SInt(64),
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(destination)
    )
    val candidate = contract(
      ModuleCategory.InterfaceAdapter,
      InterfaceProfile.BeatTransform,
      Vector(
        port("in", PortDirection.Input, request, beatData),
        port("out", PortDirection.Output, result, beatData)
      ),
      numericOperationPolicy = Some(rnePolicy),
      schema = ContractSchema.moduleContract17
    )

    assert(CategoryContractPolicy.validate(candidate).isEmpty,
      CategoryContractPolicy.validate(candidate).mkString(", "))

    val missingDestination = candidate.copy(numericOperationPolicy = Some(
      rnePolicy.copy(correctlyRoundedDestination = Some(
        NumericFieldReference("out", "missing_bits")
      ))
    ))
    assert(CategoryContractPolicy.validate(missingDestination)
      .exists(_.code == "numeric-correctly-rounded-destination"))

    val falseGlobalHalfUlp = candidate.copy(numericOperationPolicy = Some(
      rnePolicy.copy(
        errorGuarantee = ErrorGuarantee.Ulp,
        errorBoundSource = Some(
          ErrorBoundSource.ConstantRational(BigInt(1), BigInt(2))
        ),
        correctlyRoundedDestination = None
      )
    ))
    assert(CategoryContractPolicy.validate(falseGlobalHalfUlp)
      .exists(_.code == "numeric-ulp-infinite-result-applicability"))
  }

  it should "validate a field-scoped exact predicate on metadata and status records" in {
    val request = PayloadType.NumericRecord(
      "example.policy.binary32-proof-request",
      Vector(
        NumericRecordField("original_bits", ScalarFormat.binary32),
        NumericRecordField("reconstructed_bits", ScalarFormat.binary32),
        NumericRecordField("error_bound_bits", ScalarFormat.binary32)
      )
    )
    val result = PayloadType.NumericRecord(
      "example.policy.binary32-proof-result",
      Vector(
        NumericRecordField("proof_valid", ScalarFormat.UInt(1)),
        NumericRecordField("pass", ScalarFormat.UInt(1)),
        NumericRecordField("status", ScalarFormat.UInt(4))
      )
    )
    val fields = Vector(
      ScopedNumericInputDomain(
        NumericFieldReference("in", "original_bits"),
        NumericInputDomain.FiniteNormal
      ),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "reconstructed_bits"),
        NumericInputDomain.FiniteNormal
      ),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "error_bound_bits"),
        NumericInputDomain.PositiveFiniteNonzero
      )
    )
    val proof = PredicateResultReference(
      proofValid = NumericFieldReference("out", "proof_valid"),
      predicate = NumericFieldReference("out", "pass"),
      status = NumericFieldReference("out", "status")
    )
    val predicatePolicy = NumericOperationPolicy(
      rounding = RoundingMode.Exact,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.Reject,
      overflow = OverflowPolicy.NotApplicable,
      comparison = ComparisonPolicy.DecodedNumericOrder,
      intermediateFormat = ScalarFormat.Fixed(320, 149, signed = false),
      errorGuarantee = ErrorGuarantee.PredicateExact,
      rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("out"))),
      inputDomains = fields,
      predicateResult = Some(proof)
    )
    val candidate = contract(
      ModuleCategory.ProtocolController,
      InterfaceProfile.ProtocolControl,
      Vector(
        port("in", PortDirection.Input, request,
          beatData.copy(role = PortRole.Metadata)),
        port("out", PortDirection.Output, result,
          beatData.copy(role = PortRole.Status))
      ),
      state = StateScope.Beat,
      numericOperationPolicy = Some(predicatePolicy),
      schema = ContractSchema.moduleContract17
    )

    assert(CategoryContractPolicy.validate(candidate).isEmpty,
      CategoryContractPolicy.validate(candidate).mkString(", "))

    val unscoped = candidate.copy(numericOperationPolicy = Some(
      predicatePolicy.copy(inputDomains = fields.dropRight(1))
    ))
    assert(CategoryContractPolicy.validate(unscoped)
      .exists(_.code == "numeric-input-domain-unscoped"))

    val missingPredicate = candidate.copy(numericOperationPolicy = Some(
      predicatePolicy.copy(predicateResult = Some(proof.copy(
        predicate = NumericFieldReference("out", "missing_pass")
      )))
    ))
    assert(CategoryContractPolicy.validate(missingPredicate)
      .exists(_.code == "numeric-predicate-result-reference"))
  }

  it should "enforce floating-only policy applicability while retaining schema 1.4 behavior" in {
    val fixedFormat = ScalarFormat.Fixed(16, 8, signed = true)
    val ports = Vector(
      port("in", PortDirection.Input, PayloadType.Scalar(fixedFormat), beatData),
      port("out", PortDirection.Output, PayloadType.Scalar(fixedFormat), beatData)
    )
    val schema15Invalid = contract(
      ModuleCategory.QuantizationTransform,
      InterfaceProfile.BeatTransform,
      ports,
      numericOperationPolicy = Some(
        fullNumericPolicy.copy(intermediateFormat = fixedFormat)
      )
    )
    val schema14 = ContractSchema.moduleContract.copy(
      revision = SchemaRevision(1, 4),
      capabilities = ContractSchema.moduleContract.capabilities -
        ContractSchema.numericOperationPolicyApplicabilityCapability
    )
    val legacyValid = schema15Invalid.copy(
      schema = schema14,
      numericOperationPolicy = Some(
        fullNumericPolicy.copy(
          intermediateFormat = fixedFormat,
          nan = NaNPolicy.Reject
        )
      )
    )

    assert(
      CategoryContractPolicy.validate(schema15Invalid)
        .exists(_.code == "numeric-exception-policy-applicability")
    )
    assert(CategoryContractPolicy.validate(legacyValid).isEmpty)
  }

  it should "resolve rejection mechanisms to required typed ports" in {
    val floating = PayloadType.Scalar(ScalarFormat.binary16)
    val sideband = beatData.copy(role = PortRole.Sideband)
    val status = beatData.copy(role = PortRole.Status)
    val rejection = RejectEnforcement(
      guardInput = Some("domain_guard"),
      statusOutput = Some("exception_status"),
      fallback = Some(RejectFallback(
        "raw_fallback",
        "modularhwcomp.fallback.exact-raw-sample"
      ))
    )
    val rejectingPolicy = fullNumericPolicy.copy(
      nan = NaNPolicy.Reject,
      rejectEnforcement = Some(rejection)
    )
    val candidate = contract(
      ModuleCategory.QuantizationTransform,
      InterfaceProfile.BeatTransform,
      Vector(
        port("in", PortDirection.Input, floating, beatData),
        port("domain_guard", PortDirection.Input, bits, sideband),
        port("out", PortDirection.Output, floating, beatData),
        port("raw_fallback", PortDirection.Output, floating, beatData),
        port("exception_status", PortDirection.Output, bits, status)
      ),
      numericOperationPolicy = Some(rejectingPolicy)
    )

    assert(CategoryContractPolicy.validate(candidate).isEmpty)
    val missing = candidate.copy(
      numericOperationPolicy = Some(
        rejectingPolicy.copy(rejectEnforcement = None)
      )
    )
    assert(
      CategoryContractPolicy.validate(missing)
        .exists(_.code == "numeric-reject-enforcement-required")
    )
    val invalidReferences = Vector(
      rejection.copy(guardInput = Some("missing_guard")) ->
        "numeric-reject-guard-port",
      rejection.copy(statusOutput = Some("missing_status")) ->
        "numeric-reject-status-port",
      rejection.copy(fallback = Some(RejectFallback(
        "missing_fallback",
        "modularhwcomp.fallback.exact-raw-sample"
      ))) -> "numeric-reject-fallback-port"
    )
    invalidReferences.foreach { case (enforcement, code) =>
      val invalid = candidate.copy(numericOperationPolicy = Some(
        rejectingPolicy.copy(rejectEnforcement = Some(enforcement))
      ))
      assert(CategoryContractPolicy.validate(invalid).exists(_.code == code))
    }
    val unused = candidate.copy(
      numericOperationPolicy = Some(
        fullNumericPolicy.copy(rejectEnforcement = Some(rejection))
      )
    )
    assert(
      CategoryContractPolicy.validate(unused)
        .exists(_.code == "numeric-reject-enforcement-unused")
    )
  }

  it should "resolve configured error bounds to typed configuration fields" in {
    val configSchema = "example.policy.absolute-error-config"
    val configPayload = PayloadType.NumericRecord(
      configSchema,
      Vector(NumericRecordField("error_bound", ScalarFormat.UInt(16)))
    )
    val configuredPolicy = fullNumericPolicy.copy(
      errorGuarantee = ErrorGuarantee.Absolute,
      errorBoundSource = Some(
        ErrorBoundSource.ConfigurationField(configSchema, "error_bound")
      )
    )
    val candidate = contract(
      ModuleCategory.QuantizationTransform,
      InterfaceProfile.BeatTransform,
      Vector(
        port("cfg", PortDirection.Input, configPayload, beatData.copy(
          role = PortRole.Configuration,
          boundary = BoundarySemantics.Configuration
        )),
        port("in", PortDirection.Input,
          PayloadType.Scalar(ScalarFormat.binary32), beatData),
        port("out", PortDirection.Output,
          PayloadType.Scalar(ScalarFormat.binary32), beatData)
      ),
      numericOperationPolicy = Some(configuredPolicy)
    )

    assert(CategoryContractPolicy.validate(candidate).isEmpty)
    val unresolved = candidate.copy(numericOperationPolicy = Some(
      configuredPolicy.copy(errorBoundSource = Some(
        ErrorBoundSource.ConfigurationField(configSchema, "missing_bound")
      ))
    ))
    assert(
      CategoryContractPolicy.validate(unresolved)
        .exists(_.code == "numeric-error-bound-config-field")
    )
    val optionalConfig = candidate.copy(ports = candidate.ports.map { port =>
      if (port.name == "cfg")
        port.copy(semantics = port.semantics.copy(optional = true))
      else port
    })
    assert(
      CategoryContractPolicy.validate(optionalConfig)
        .exists(_.code == "numeric-error-bound-config-field")
    )
  }

  it should "apply category rules through the contributor validator" in {
    val invalid = positive.head._2.copy(
      interfaceProfile = InterfaceProfile.ProtocolControl
    )
    val evidence = ContributorEvidence(
      owner = "example",
      sourcePath = "src/main/scala/example/Adapter.scala",
      testPath = "src/test/scala/example/AdapterSpec.scala",
      conformanceCasePath = "conformance/example.adapter.json",
      parameterSets = Vector.empty,
      semanticOracle = None,
      inverseRoundTripTest = None,
      verifiesBackpressure = false,
      verifiesMalformedInput = false,
      verifiesNegativeComposition = false
    )
    val issues = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(invalid), evidence),
      QualificationStage.Proposed
    )

    assert(issues.exists(_.code == "category-profile"))
  }

  it should "allow bridge provenance but not let it bypass category policy" in {
    val legacyManifest = ModuleManifest(
      name = "LegacyFormatEncoder",
      version = 1,
      inputs = Vector(PortSchema("in", SampleDomain(16, 1, signed = false))),
      outputs = Vector(
        PortSchema("out", FormatByteDomain(1, "legacy-format-v1"))
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(2),
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("legacy-format")
    )
    val bridged = LegacyManifestBridge.wrap(
      legacyManifest,
      ModuleIdentity.requireValid("example.legacy.format-encoder"),
      ModuleCategory.FormatEncapsulation,
      InterfaceProfile.FormatBoundary
    )

    assert(CategoryContractPolicy.validate(bridged).isEmpty)
    assert(
      CategoryContractPolicy
        .validate(bridged.copy(category = ModuleCategory.ProtocolController))
        .exists(_.code == "category-profile")
    )
  }

  it should "reject Legacy payloads from native contracts" in {
    val native = positive.head._2.copy(
      ports = positive.head._2.ports.map(
        _.copy(payload = PayloadType.Legacy(SampleDomain(16, 1, signed = false)))
      )
    )
    assert(
      CategoryContractPolicy
        .validate(native)
        .exists(_.code == "native-legacy-payload")
    )
  }
}
