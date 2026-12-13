/*
 * ReMoZ | conformance | CategoryContractPolicy
 *
 * Enforceable category rules for contributor-facing module contracts.
 * - Method: validate.
 */

package modularhwcomp.conformance

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{CorrectnessClass, FormatByteDomain, StateScope}
import modularhwcomp.manifest.schema._

/**
  * Enforceable category rules for contributor-facing module contracts.
  *
  * A category says what a module does; an interface profile says how one
  * transaction is shaped; each port supplies the exact representation and
  * protocol. The three levels are deliberately separate, so the library does
  * not pretend that every predictor, store, or encoder has one physical IO
  * bundle while still rejecting contracts that do not satisfy their category.
  */
object CategoryContractPolicy {
  val allowedProfiles: Map[ModuleCategory, Set[InterfaceProfile]] = Map(
    ModuleCategory.InterfaceAdapter -> Set(
      InterfaceProfile.BeatTransform,
      InterfaceProfile.BlockTransform,
      InterfaceProfile.FrameTransform,
      InterfaceProfile.FormatBoundary
    ),
    ModuleCategory.ProtocolController -> Set(InterfaceProfile.ProtocolControl),
    ModuleCategory.StorageBuffering -> Set(
      InterfaceProfile.BeatTransform,
      InterfaceProfile.BlockTransform,
      InterfaceProfile.FrameTransform,
      InterfaceProfile.AddressedStore
    ),
    ModuleCategory.BlockScheduling -> Set(
      InterfaceProfile.BlockTransform,
      InterfaceProfile.FrameTransform
    ),
    ModuleCategory.QuantizationTransform -> Set(
      InterfaceProfile.BeatTransform,
      InterfaceProfile.BlockTransform,
      InterfaceProfile.FrameTransform
    ),
    ModuleCategory.PredictionStatistics -> Set(
      InterfaceProfile.BeatTransform,
      InterfaceProfile.BlockTransform,
      InterfaceProfile.FrameTransform
    ),
    ModuleCategory.BitstreamEntropy -> Set(
      InterfaceProfile.BeatTransform,
      InterfaceProfile.BlockTransform,
      InterfaceProfile.FrameTransform
    ),
    ModuleCategory.FormatEncapsulation -> Set(InterfaceProfile.FormatBoundary)
  )

  def validate(contract: ModuleContract): Vector[ConformanceIssue] = {
    val issues = Vector.newBuilder[ConformanceIssue]
    val inputs = contract.inputs
    val outputs = contract.outputs

    def dataInputs = inputs.filter(_.semantics.role == PortRole.Data)
    def dataOutputs = outputs.filter(_.semantics.role == PortRole.Data)
    def add(code: String, message: String): Unit =
      issues += ConformanceIssue(code, message)
    def requireDataTransform(category: String): Unit = {
      if (dataInputs.isEmpty || dataOutputs.isEmpty)
        add(
          "category-data-flow",
          s"$category requires at least one data input and one data output"
        )
    }

    if (!allowedProfiles.getOrElse(contract.category, Set.empty).contains(
          contract.interfaceProfile
        ))
      add(
        "category-profile",
        s"category ${contract.category.id} does not allow profile " +
          contract.interfaceProfile.id
      )

    if (
      contract.legacy.isEmpty &&
      contract.ports.exists(_.payload.isInstanceOf[PayloadType.Legacy])
    )
      add(
        "native-legacy-payload",
        "a native contract cannot use Legacy payloads; declare its exact typed payload"
      )
    contract.ports.foreach { port =>
      port.payload match {
        case _: PayloadType.FramedNumericRecord
            if port.semantics.role != PortRole.Data ||
              port.semantics.transfer != TransferProtocol.ReadyValid ||
              port.semantics.boundary != BoundarySemantics.Frame ||
              port.semantics.ordering != OrderingSemantics.InOrder =>
          add(
            "framed-numeric-record-semantics",
            "a framed numeric record requires a data-role ready/valid frame " +
              "port with in-order delivery"
          )
        case _ =>
      }
    }
    val numericDataPorts =
      (dataInputs ++ dataOutputs).filter(port => isNumeric(port.payload))
    val usesScopedNumericSemantics =
      contract.schema.capabilities.contains(
        ContractSchema.scopedNumericSemanticsCapability
      ) && contract.numericOperationPolicy.exists(_.usesScopedNumericSemantics)
    val numericPolicyPorts =
      if (usesScopedNumericSemantics)
        contract.ports.filter(port => isNumeric(port.payload))
      else numericDataPorts
    if (contract.numericOperationPolicy.nonEmpty && numericPolicyPorts.isEmpty)
      add(
        "numeric-operation-policy-without-numeric-data",
        "a numeric operation policy requires at least one typed numeric data port"
      )

    val arithmeticPolicyCategories = Set[ModuleCategory](
      ModuleCategory.QuantizationTransform,
      ModuleCategory.PredictionStatistics
    )
    val requiresOperationPolicy =
      contract.legacy.isEmpty &&
        arithmeticPolicyCategories.contains(contract.category) &&
        (dataInputs ++ dataOutputs).exists(port =>
          requiresNumericOperationPolicy(port.payload)
        )
    if (requiresOperationPolicy && contract.numericOperationPolicy.isEmpty)
      add(
        "numeric-operation-policy-required",
        "native floating-point or fixed-point arithmetic requires a complete numeric operation policy"
      )

    val usesApplicabilityEnforcement =
      contract.schema.capabilities.contains(
        ContractSchema.numericOperationPolicyApplicabilityCapability
      )
    if (usesApplicabilityEnforcement)
      contract.numericOperationPolicy.foreach { policy =>
        issues ++= validateNumericOperationPolicy(
          contract,
          policy,
          dataInputs,
          dataOutputs
        )
      }

    contract.category match {
      case ModuleCategory.InterfaceAdapter =>
        requireDataTransform("interface-adapter")

      case ModuleCategory.ProtocolController =>
        val commandInput = inputs.exists(port =>
          port.semantics.role == PortRole.Configuration ||
            port.semantics.role == PortRole.Metadata
        )
        val resultOutput = outputs.exists(port =>
          port.semantics.role == PortRole.Status ||
            port.semantics.role == PortRole.Metadata
        )
        if (!commandInput || !resultOutput)
          add(
            "category-protocol-roles",
            "protocol-controller requires a configuration/metadata input and a status/metadata output"
          )

      case ModuleCategory.StorageBuffering =>
        requireDataTransform("storage-buffering")
        if (contract.stateScope == StateScope.Stateless)
          add("category-storage-state", "storage-buffering cannot be stateless")
        if (contract.interfaceProfile == InterfaceProfile.AddressedStore) {
          val addressedInput = inputs.exists(isAddressed)
          val addressedOutput = outputs.exists(isAddressed)
          if (!addressedInput || !addressedOutput)
            add(
              "category-addressed-store",
              "addressed-store requires addressed semantics on both input and output sides"
            )
        }

      case ModuleCategory.BlockScheduling =>
        requireDataTransform("block-scheduling")
        val explicitBlock = (dataInputs ++ dataOutputs).exists(port =>
          port.payload.isInstanceOf[PayloadType.Block] ||
            port.payload.isInstanceOf[PayloadType.BlockSample] ||
            port.semantics.boundary == BoundarySemantics.Block
        )
        if (!explicitBlock)
          add(
            "category-block-semantics",
            "block-scheduling requires an explicit block payload or block boundary"
          )

      case ModuleCategory.QuantizationTransform =>
        requireDataTransform("quantization-transform")
        if ((dataInputs ++ dataOutputs).exists(port => !isNumeric(port.payload)))
          add(
            "category-numeric-payload",
            "quantization-transform data ports must carry numeric Scalar or Block payloads"
          )

      case ModuleCategory.PredictionStatistics =>
        if (dataInputs.isEmpty)
          add(
            "category-statistics-input",
            "prediction-statistics requires at least one data input"
          )
        val result = outputs.exists(port =>
          Set[PortRole](PortRole.Data, PortRole.Metadata, PortRole.Status).contains(
            port.semantics.role
          )
        )
        if (!result)
          add(
            "category-statistics-output",
            "prediction-statistics requires a data, metadata, or status output"
          )

      case ModuleCategory.BitstreamEntropy =>
        requireDataTransform("bitstream-entropy")

      case ModuleCategory.FormatEncapsulation =>
        requireDataTransform("format-encapsulation")
        if (!contract.ports.exists(hasExactBytes))
          add(
            "category-format-identity",
            "format-encapsulation requires an exact formatted-byte input or output"
          )
    }

    issues.result()
  }

  /**
    * Schema-1.5 checks that attach policy vocabulary to actual typed ports.
    * Schema-1.4 contracts deliberately retain their original validation.
    */
  private def validateNumericOperationPolicy(
      contract: ModuleContract,
      policy: NumericOperationPolicy,
      dataInputs: Vector[PortContract],
      dataOutputs: Vector[PortContract]
  ): Vector[ConformanceIssue] = {
    val issues = Vector.newBuilder[ConformanceIssue]
    def add(code: String, message: String): Unit =
      issues += ConformanceIssue(code, message)
    def isFloating(format: ScalarFormat): Boolean = format match {
      case _: ScalarFormat.IeeeBinary => true
      case ScalarFormat.BFloat16      => true
      case _                          => false
    }
    def resolveRecordField(
        ports: Vector[PortContract],
        reference: NumericFieldReference
    ): Option[(PortContract, NumericRecordField)] =
      ports.find(port =>
        port.name == reference.portName && !port.semantics.optional
      ).flatMap { port =>
        port.payload match {
          case PayloadType.NumericRecord(_, fields) =>
            fields.find(_.name == reference.fieldName).map(field => port -> field)
          case PayloadType.Scalar(format, 1, _)
              if reference.fieldName == "samples" =>
            Some(port -> NumericRecordField("samples", format))
          case _ => None
        }
      }

    val supportsScopedNumericSemantics =
      contract.schema.capabilities.contains(
        ContractSchema.scopedNumericSemanticsCapability
      )
    val usesScopedNumericSemantics =
      supportsScopedNumericSemantics && policy.usesScopedNumericSemantics
    val policyInputs =
      if (usesScopedNumericSemantics) contract.inputs else dataInputs
    val policyOutputs =
      if (usesScopedNumericSemantics) contract.outputs else dataOutputs

    val dataFormats =
      (policyInputs ++ policyOutputs)
        .flatMap(port => containedScalarFormats(port.payload))
    val participatingFormats = dataFormats :+ policy.intermediateFormat
    val floatingParticipates = participatingFormats.exists(isFloating)
    val floatingInputParticipates = policyInputs
      .flatMap(port => containedScalarFormats(port.payload))
      .exists(isFloating)
    val floatingFieldsAreNotApplicable =
      policy.nan == NaNPolicy.NotApplicable &&
        policy.infinity == InfinityPolicy.NotApplicable &&
        policy.subnormal == SubnormalPolicy.NotApplicable &&
        policy.signedZero == SignedZeroPolicy.NotApplicable

    if (floatingParticipates && usesScopedNumericSemantics) {
      val missingOperandPolicy =
        floatingInputParticipates &&
          (policy.nan == NaNPolicy.NotApplicable ||
            policy.infinity == InfinityPolicy.NotApplicable)
      val missingValuePolicy =
        policy.subnormal == SubnormalPolicy.NotApplicable ||
          policy.signedZero == SignedZeroPolicy.NotApplicable
      if (missingOperandPolicy || missingValuePolicy)
        add(
          "numeric-exception-policy-applicability",
          "floating operands require explicit NaN/infinity handling and any floating participation requires explicit subnormal/signed-zero handling"
        )
      if (!floatingInputParticipates &&
          (policy.nan != NaNPolicy.NotApplicable ||
            policy.infinity != InfinityPolicy.NotApplicable))
        add(
          "numeric-exception-policy-applicability",
          "NaN and infinity operand policies must be not-applicable when no floating input participates"
        )
    } else if (floatingParticipates && (
          policy.nan == NaNPolicy.NotApplicable ||
            policy.infinity == InfinityPolicy.NotApplicable ||
            policy.subnormal == SubnormalPolicy.NotApplicable ||
            policy.signedZero == SignedZeroPolicy.NotApplicable
        ))
      add(
        "numeric-exception-policy-applicability",
        "IEEE/bfloat participation requires explicit NaN, infinity, subnormal, and signed-zero policies"
      )
    if (!floatingParticipates && !floatingFieldsAreNotApplicable)
      add(
        "numeric-exception-policy-applicability",
        "non-floating arithmetic requires NaN, infinity, subnormal, and signed-zero policies to be not-applicable"
      )

    val numericInputFormats =
      policyInputs.flatMap(port => containedScalarFormats(port.payload))
    policy.comparison match {
      case ComparisonPolicy.DecodedNumericOrder =>
        val exactScopedFloatingPredicate =
          usesScopedNumericSemantics &&
            policy.errorGuarantee == ErrorGuarantee.PredicateExact &&
            policy.inputDomains.nonEmpty &&
            policy.intermediateFormat.isInstanceOf[ScalarFormat.Fixed] &&
            numericInputFormats.nonEmpty && numericInputFormats.forall(isFloating)
        if (!exactScopedFloatingPredicate)
          policy.intermediateFormat match {
            case fixed: ScalarFormat.Fixed
                if numericInputFormats.nonEmpty &&
                  numericInputFormats.forall(_ == fixed) =>
            case _ =>
              add(
                "numeric-comparison-policy-domain",
                "decoded-numeric-order requires matching fixed-point inputs, or a schema-1.7 field-scoped floating predicate with an exact fixed-point intermediate"
              )
          }
      case ComparisonPolicy.IeeePartialOrder | ComparisonPolicy.IeeeTotalOrder =>
        if (!isFloating(policy.intermediateFormat) ||
            numericInputFormats.exists(format => !isFloating(format)))
          add(
            "numeric-comparison-policy-domain",
            "IEEE comparison order requires floating data inputs and a floating intermediate representation"
          )
      case _ =>
    }

    val fixedComparison =
      numericInputFormats.exists(_.isInstanceOf[ScalarFormat.Fixed]) &&
        policy.comparison != ComparisonPolicy.NotApplicable
    if (fixedComparison &&
        policy.comparison != ComparisonPolicy.DecodedNumericOrder)
      add(
        "numeric-comparison-policy-domain",
        "a fixed-point numeric comparison must use decoded-numeric-order"
      )

    if (policy.errorGuarantee == ErrorGuarantee.PredicateExact) {
      if (policy.predicateResult.isEmpty &&
          (dataOutputs.isEmpty ||
            dataOutputs.exists(port => !port.payload.isInstanceOf[PayloadType.Bits])))
        add(
          "numeric-predicate-exact-output",
          "predicate-exact requires one or more data outputs and every data output must carry Bits"
        )
      if (contract.correctness != CorrectnessClass.Exact)
        add(
          "numeric-predicate-exact-correctness",
          "predicate-exact requires the module correctness class Exact"
        )
    }

    if (policy.errorGuarantee == ErrorGuarantee.CorrectlyRounded &&
        contract.correctness != CorrectnessClass.Exact)
      add(
        "numeric-correctly-rounded-correctness",
        "correctly-rounded requires the module correctness class Exact"
      )

    if (supportsScopedNumericSemantics &&
        policy.errorGuarantee == ErrorGuarantee.Ulp &&
        policy.overflow == OverflowPolicy.ToInfinity)
      add(
        "numeric-ulp-infinite-result-applicability",
        "an unconditional ULP bound cannot cover an overflow-to-infinity result"
      )

    policy.correctlyRoundedDestination.foreach { reference =>
      val valid = resolveRecordField(contract.outputs, reference).exists {
        case (_, field) => field.format.isNumeric
      }
      if (!valid)
        add(
          "numeric-correctly-rounded-destination",
          s"correctly-rounded destination '${reference.portName}.${reference.fieldName}' must resolve to a required numeric record field or lane-one Scalar samples field"
        )
    }

    policy.inputDomains.foreach { scoped =>
      val valid = resolveRecordField(contract.inputs, scoped.field).exists {
        case (_, field) => field.format.isInstanceOf[ScalarFormat.IeeeBinary]
      }
      if (!valid)
        add(
          "numeric-input-domain-reference",
          s"numeric input domain '${scoped.field.portName}.${scoped.field.fieldName}' must resolve to a required IEEE-binary record field or lane-one Scalar samples field"
        )
    }

    if (usesScopedNumericSemantics &&
        policy.errorGuarantee == ErrorGuarantee.PredicateExact) {
      val scopedFields = policy.inputDomains.map(_.field).toSet
      val floatingInputFields = contract.inputs.flatMap { port =>
        port.payload match {
          case PayloadType.NumericRecord(_, fields) =>
            fields.collect {
              case field if isFloating(field.format) =>
                NumericFieldReference(port.name, field.name)
            }
          case _ => Vector.empty
        }
      }.toSet
      if (!floatingInputFields.subsetOf(scopedFields))
        add(
          "numeric-input-domain-unscoped",
          "every floating NumericRecord input field of a scoped exact predicate requires an explicit input domain"
        )
    }

    policy.predicateResult.foreach { result =>
      val proofValid = resolveRecordField(contract.outputs, result.proofValid)
      val predicate = resolveRecordField(contract.outputs, result.predicate)
      val status = resolveRecordField(contract.outputs, result.status)
      val valid = (proofValid, predicate, status) match {
        case (Some((proofPort, proofField)), Some((predicatePort, predicateField)),
              Some((statusPort, statusField))) =>
          proofPort.name == predicatePort.name &&
            proofPort.name == statusPort.name &&
            proofPort.semantics.role == PortRole.Status &&
            predicatePort.semantics.role == PortRole.Status &&
            statusPort.semantics.role == PortRole.Status &&
            proofField.format == ScalarFormat.UInt(1) &&
            predicateField.format == ScalarFormat.UInt(1) &&
            statusField.format.isInstanceOf[ScalarFormat.UInt]
        case _ => false
      }
      if (!valid)
        add(
          "numeric-predicate-result-reference",
          "proof validity, predicate, and status must resolve to distinct fields of one required Status NumericRecord output; validity/predicate are UInt(1) and status is UInt"
        )
    }

    if (policy.errorGuarantee == ErrorGuarantee.ExactValue) {
      if (!dataInputs.exists(port => isNumeric(port.payload)) ||
          !dataOutputs.exists(port => isNumeric(port.payload)))
        add(
          "numeric-exact-value-data-flow",
          "exact-value requires at least one numeric data input and one numeric data output"
        )
      if (contract.correctness != CorrectnessClass.Exact)
        add(
          "numeric-exact-value-correctness",
          "exact-value requires the module correctness class Exact"
        )
    }
    if (policy.hasReject && policy.rejectEnforcement.isEmpty)
      add(
        "numeric-reject-enforcement-required",
        "every rejected exceptional-value class requires a typed guard, status output, or fallback"
      )
    if (!policy.hasReject && policy.rejectEnforcement.nonEmpty)
      add(
        "numeric-reject-enforcement-unused",
        "reject enforcement is invalid when the policy rejects no exceptional-value class"
      )

    policy.rejectEnforcement.foreach { enforcement =>
      enforcement.guardInput.foreach { portName =>
        val valid = contract.inputs.exists(port =>
          port.name == portName && !port.semantics.optional &&
            Set[PortRole](PortRole.Sideband, PortRole.Configuration)
              .contains(port.semantics.role)
        )
        if (!valid)
          add(
            "numeric-reject-guard-port",
            s"reject guard '$portName' must name a required sideband/configuration input"
          )
      }
      enforcement.statusOutput.foreach { portName =>
        val valid = contract.outputs.exists(port =>
          port.name == portName && !port.semantics.optional &&
            port.semantics.role == PortRole.Status
        )
        if (!valid)
          add(
            "numeric-reject-status-port",
            s"reject status '$portName' must name a required status output"
          )
      }
      enforcement.fallback.foreach { fallback =>
        val valid = contract.outputs.exists(port =>
          port.name == fallback.outputPort && !port.semantics.optional &&
            port.semantics.role == PortRole.Data
        )
        if (!valid)
          add(
            "numeric-reject-fallback-port",
            s"reject fallback '${fallback.outputPort}' must name a required data output"
          )
      }
    }

    policy.errorBoundSource.foreach {
      case ErrorBoundSource.ConfigurationField(schemaId, fieldName) =>
        val resolved = contract.inputs.exists { port =>
          port.semantics.role == PortRole.Configuration &&
            !port.semantics.optional && (port.payload match {
            case PayloadType.NumericRecord(candidateSchema, fields) =>
              candidateSchema == schemaId && fields.exists(_.name == fieldName)
            case _ => false
          })
        }
        if (!resolved)
          add(
            "numeric-error-bound-config-field",
            s"error-bound field '$schemaId.$fieldName' must resolve to a typed configuration input"
          )
      case _ =>
    }

    issues.result()
  }

  private def isAddressed(port: PortContract): Boolean =
    port.semantics.boundary == BoundarySemantics.Addressed ||
      port.semantics.ordering == OrderingSemantics.ExplicitAddress

  private def isNumeric(payload: PayloadType): Boolean = {
    val formats = containedScalarFormats(payload)
    formats.nonEmpty && formats.forall(_.isNumeric)
  }

  private def requiresNumericOperationPolicy(payload: PayloadType): Boolean =
    containedScalarFormats(payload).exists {
      case _: ScalarFormat.IeeeBinary => true
      case ScalarFormat.BFloat16      => true
      case _: ScalarFormat.Fixed      => true
      case _                          => false
    }

  private def containedScalarFormats(payload: PayloadType): Vector[ScalarFormat] =
    payload match {
      case PayloadType.Scalar(format, _, _)                 => Vector(format)
      case PayloadType.Block(format, _)                     => Vector(format)
      case PayloadType.BlockSample(format, _)               => Vector(format)
      case PayloadType.ScalarBlockRecord(_, format, _, _)   => Vector(format)
      case PayloadType.NumericBlockRecord(_, format, _, _)  => Vector(format)
      case PayloadType.NumericRecord(_, fields)             => fields.map(_.format)
      case PayloadType.FramedNumericRecord(_, lane, _, frame, _) =>
        (lane ++ frame).map(_.format)
      case _                                                => Vector.empty
    }

  private def hasExactBytes(port: PortContract): Boolean = port.payload match {
    case PayloadType.Bytes(_, Some(_)) => true
    case PayloadType.Legacy(_: FormatByteDomain) => true
    case _ => false
  }
}
