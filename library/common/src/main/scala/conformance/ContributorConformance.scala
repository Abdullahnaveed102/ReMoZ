/*
 * ReMoZ | conformance | ContributorConformance
 *
 * Pure validation shared by unit tests, local scripts, and future CI.
 * - Methods: requiredRuntimeObligations, minimumMHzForPart, validate.
 */

package modularhwcomp.conformance

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{
  BoundedLossyQuantizationContracts,
  ExactBlockBitPackingContracts,
  StorageContracts
}
import modularhwcomp.manifest.registry.RegistryEntry
import modularhwcomp.manifest.schema.{
  BoundarySemantics,
  ContractSchema,
  InterfaceProfile,
  ModuleContract,
  ModuleCategory,
  OrderingSemantics,
  PayloadType,
  PortRole,
  TransferProtocol,
  TypeCompatibility
}

/** Qualification is evidence maturity, not a module-name or interface version. */
sealed trait QualificationStage { def rank: Int; def id: String }
object QualificationStage {
  case object Proposed extends QualificationStage {
    override val rank: Int = 0
    override val id: String = "proposed"
  }
  case object Functional extends QualificationStage {
    override val rank: Int = 1
    override val id: String = "functional"
  }
  case object Interoperable extends QualificationStage {
    override val rank: Int = 2
    override val id: String = "interoperable"
  }
  case object PhysicallyQualified extends QualificationStage {
    override val rank: Int = 3
    override val id: String = "physically-qualified"
  }
  case object ProductionSelected extends QualificationStage {
    override val rank: Int = 4
    override val id: String = "production-selected"
  }
}

final case class PhysicalEvidence(
    targetPart: String,
    targetMHz: Double,
    achievedMHz: Double,
    timingReport: String,
    utilizationReport: String
)

/**
  * Executable behaviors required at a reusable module's public boundary.
  *
  * These names deliberately describe observable behavior rather than a
  * particular testbench implementation.  A contributor may use chiseltest,
  * cocotb, formal properties, or another independent harness, but the retained
  * evidence must say exactly which obligations it exercised.
  */
sealed trait RuntimeConformanceObligation { def id: String }
object RuntimeConformanceObligation {
  case object StablePayloadUnderStall extends RuntimeConformanceObligation {
    override val id: String = "stable-payload-under-stall"
  }
  case object ResetEpochRecovery extends RuntimeConformanceObligation {
    override val id: String = "reset-epoch-recovery"
  }
  case object CanonicalFrameLifecycle extends RuntimeConformanceObligation {
    override val id: String = "canonical-frame-lifecycle"
  }
  case object OrderedBlockLifecycle extends RuntimeConformanceObligation {
    override val id: String = "ordered-block-lifecycle"
  }
  case object AddressedStoreOwnership extends RuntimeConformanceObligation {
    override val id: String = "addressed-store-ownership"
  }
  case object MalformedInputRecovery extends RuntimeConformanceObligation {
    override val id: String = "malformed-input-recovery"
  }
  case object ExactInverseRoundTrip extends RuntimeConformanceObligation {
    override val id: String = "exact-inverse-round-trip"
  }
  case object BoundedErrorReconstruction extends RuntimeConformanceObligation {
    override val id: String = "bounded-error-reconstruction"
  }
  case object RejectedInvalidComposition extends RuntimeConformanceObligation {
    override val id: String = "rejected-invalid-composition"
  }

  val all: Set[RuntimeConformanceObligation] = Set(
    StablePayloadUnderStall,
    ResetEpochRecovery,
    CanonicalFrameLifecycle,
    OrderedBlockLifecycle,
    AddressedStoreOwnership,
    MalformedInputRecovery,
    ExactInverseRoundTrip,
    BoundedErrorReconstruction,
    RejectedInvalidComposition
  )
}

/** Paths and results supplied with a reusable-module contribution. */
final case class ContributorEvidence(
    owner: String,
    sourcePath: String,
    testPath: String,
    conformanceCasePath: String,
    parameterSets: Vector[String],
    semanticOracle: Option[String],
    inverseRoundTripTest: Option[String],
    verifiesBackpressure: Boolean,
    verifiesMalformedInput: Boolean,
    verifiesNegativeComposition: Boolean,
    verifiedRuntimeObligations: Set[RuntimeConformanceObligation] = Set.empty,
    physical: Option[PhysicalEvidence] = None,
    selectionRationale: Option[String] = None
)

final case class ContributorSubmission(
    entry: RegistryEntry,
    evidence: ContributorEvidence
)

final case class ConformanceIssue(code: String, message: String) {
  require(code.nonEmpty)
  require(message.nonEmpty)
}

/** Pure validation shared by unit tests, local scripts, and future CI. */
object ContributorConformance {
  /** Conservative floor for an unknown or not-yet-published physical target. */
  val projectMinimumMHz: Double = 300.0
  /** Current common-target publication tier for the two registered parts. */
  val commonQualificationMHz: Double = 250.0
  /** Explicit stronger tier retained for historical and high-performance studies. */
  val highPerformanceQualificationMHz: Double = 300.0
  val v80Part: String = "xcv80-lsva4737-2MHP-e-S"
  val u280Part: String = "xcu280-fsvh2892-2L-e"
  val v80MinimumMHz: Double = commonQualificationMHz
  val u280MinimumMHz: Double = commonQualificationMHz

  /** Derive the exact reusable-boundary checks implied by a contract. */
  def requiredRuntimeObligations(
      contract: ModuleContract
  ): Set[RuntimeConformanceObligation] = {
    import RuntimeConformanceObligation._

    val required = Set.newBuilder[RuntimeConformanceObligation]
    val readyValidOutput = contract.outputs.exists(
      _.semantics.transfer == TransferProtocol.ReadyValid)
    val dataBoundaries = contract.ports.collect {
      case port if port.semantics.role == PortRole.Data => port.semantics.boundary
    }.toSet
    val parsesExternalFormat =
      contract.interfaceProfile == InterfaceProfile.FormatBoundary ||
        contract.inputs.exists {
          _.payload match {
            case PayloadType.Bytes(_, Some(_)) => true
            case _                             => false
          }
        }

    if (readyValidOutput) required += StablePayloadUnderStall
    if (contract.stateScope != modularhwcomp.manifest.StateScope.Stateless)
      required += ResetEpochRecovery
    if (dataBoundaries.contains(BoundarySemantics.Frame))
      required += CanonicalFrameLifecycle
    if (dataBoundaries.contains(BoundarySemantics.Block))
      required += OrderedBlockLifecycle
    if (contract.interfaceProfile == InterfaceProfile.AddressedStore)
      required += AddressedStoreOwnership
    if (parsesExternalFormat) required += MalformedInputRecovery
    contract.correctness match {
      case modularhwcomp.manifest.CorrectnessClass.AbsoluteErrorBound(_) =>
        required += BoundedErrorReconstruction
      case modularhwcomp.manifest.CorrectnessClass.Exact if contract.inverse.nonEmpty =>
        required += ExactInverseRoundTrip
      case _ =>
    }
    required += RejectedInvalidComposition
    required.result()
  }

  /**
    * Publication qualification is part-specific.  The current release uses
    * a common 250 MHz floor for Versal V80 and Alveo U280. An explicitly
    * requested stronger tier still uses the three-argument validator; old
    * 300 MHz evidence is not relabeled. Unknown parts retain the conservative
    * 300 MHz fallback until their policy is published.
    */
  def minimumMHzForPart(targetPart: String): Double =
    targetPart.trim.toLowerCase match {
      case part if part == v80Part.toLowerCase => v80MinimumMHz
      case part if part == u280Part.toLowerCase => u280MinimumMHz
      case _ => projectMinimumMHz
    }

  def validate(
      submission: ContributorSubmission,
      requestedStage: QualificationStage
  ): Vector[ConformanceIssue] = {
    val minimumMHz = submission.evidence.physical
      .map(physical => minimumMHzForPart(physical.targetPart))
      .getOrElse(projectMinimumMHz)
    validate(submission, requestedStage, minimumMHz)
  }

  def validate(
      submission: ContributorSubmission,
      requestedStage: QualificationStage,
      minimumMHz: Double
  ): Vector[ConformanceIssue] = {
    require(
      java.lang.Double.isFinite(minimumMHz) && minimumMHz > 0.0,
      "minimum frequency must be finite and positive"
    )

    val contract = submission.entry.contract
    val evidence = submission.evidence
    val issues = Vector.newBuilder[ConformanceIssue]

    ContractSchema.latestModuleContract.accepts(contract.schema).left.foreach { message =>
      issues += ConformanceIssue("schema", message)
    }

    if (evidence.owner.trim.isEmpty)
      issues += ConformanceIssue("owner", "a contributor or owning namespace is required")

    Vector(
      "source" -> evidence.sourcePath,
      "test" -> evidence.testPath,
      "conformance-case" -> evidence.conformanceCasePath
    ).foreach { case (kind, path) =>
      if (!isWorkspaceRelative(path))
        issues += ConformanceIssue(
          s"$kind-path",
          s"$kind path must be a non-empty workspace-relative path without '..'"
        )
    }

    validateProfile(submission).foreach(issues += _)
    CategoryContractPolicy.validate(contract).foreach(issues += _)

    if (requestedStage.rank >= QualificationStage.Functional.rank) {
      if (evidence.parameterSets.isEmpty || evidence.parameterSets.exists(_.trim.isEmpty))
        issues += ConformanceIssue(
          "parameter-matrix",
          "at least one named elaboration parameter set is required"
        )
      if (evidence.semanticOracle.forall(_.trim.isEmpty))
        issues += ConformanceIssue(
          "semantic-oracle",
          "functional qualification requires an independent semantic oracle"
        )
    }

    if (requestedStage.rank >= QualificationStage.Interoperable.rank) {
      val hasReadyValid = contract.ports.exists(
        _.semantics.transfer == TransferProtocol.ReadyValid
      )
      if (hasReadyValid && !evidence.verifiesBackpressure)
        issues += ConformanceIssue(
          "backpressure",
          "ready/valid ports require arbitrary-stall and stable-payload tests"
        )

      if (contract.inverse.nonEmpty && evidence.inverseRoundTripTest.forall(_.trim.isEmpty))
        issues += ConformanceIssue(
          "inverse-round-trip",
          "a module that names an inverse requires round-trip evidence"
        )

      val parsesExternalFormat =
        contract.interfaceProfile == InterfaceProfile.FormatBoundary ||
          contract.ports.exists {
            _.payload match {
              case PayloadType.Bytes(_, Some(_)) => true
              case _ => false
            }
          }
      if (parsesExternalFormat && !evidence.verifiesMalformedInput)
        issues += ConformanceIssue(
          "malformed-input",
          "format-facing modules require truncation/malformed-input and recovery tests"
        )

      if (!evidence.verifiesNegativeComposition)
        issues += ConformanceIssue(
          "negative-composition",
          "interoperable qualification requires at least one rejected invalid edge"
        )

      val missingObligations = requiredRuntimeObligations(contract) --
        evidence.verifiedRuntimeObligations
      missingObligations.toVector.sortBy(_.id).foreach { obligation =>
        issues += ConformanceIssue(
          s"runtime-obligation-${obligation.id}",
          s"interoperable qualification requires retained evidence for ${obligation.id}"
        )
      }
    }

    if (requestedStage.rank >= QualificationStage.PhysicallyQualified.rank) {
      evidence.physical match {
        case None =>
          issues += ConformanceIssue(
            "physical-evidence",
            "physical qualification requires timing and utilization evidence"
          )
        case Some(physical) =>
          if (physical.targetPart.trim.isEmpty)
            issues += ConformanceIssue("target-part", "physical evidence requires a target part")
          if (!java.lang.Double.isFinite(physical.targetMHz) || physical.targetMHz < minimumMHz)
            issues += ConformanceIssue(
              "frequency-target",
              f"declared target ${physical.targetMHz}%.2f MHz is below $minimumMHz%.2f MHz"
            )
          if (!java.lang.Double.isFinite(physical.achievedMHz) || physical.achievedMHz < physical.targetMHz)
            issues += ConformanceIssue(
              "timing-closure",
              f"achieved ${physical.achievedMHz}%.2f MHz is below declared target " +
                f"${physical.targetMHz}%.2f MHz"
            )
          if (!isWorkspaceRelative(physical.timingReport))
            issues += ConformanceIssue(
              "timing-report",
              "timing report must be a workspace-relative evidence path"
            )
          if (!isWorkspaceRelative(physical.utilizationReport))
            issues += ConformanceIssue(
              "utilization-report",
              "utilization report must be a workspace-relative evidence path"
            )
      }
    }

    if (
      requestedStage.rank >= QualificationStage.ProductionSelected.rank &&
      evidence.selectionRationale.forall(_.trim.isEmpty)
    )
      issues += ConformanceIssue(
        "selection-rationale",
        "production selection requires a workload/constraint rationale"
      )

    issues.result()
  }

  private def validateProfile(
      submission: ContributorSubmission
  ): Vector[ConformanceIssue] = {
    val contract = submission.entry.contract
    val issues = Vector.newBuilder[ConformanceIssue]

    def hasRole(role: PortRole): Boolean = contract.ports.exists(_.semantics.role == role)
    def hasBoundary(boundary: BoundarySemantics): Boolean =
      contract.ports.exists(_.semantics.boundary == boundary)

    contract.interfaceProfile match {
      case InterfaceProfile.BeatTransform =>
        if (!hasBoundary(BoundarySemantics.Beat))
          issues += ConformanceIssue(
            "interface-profile",
            "beat-transform profile requires at least one beat-boundary port"
          )
      case InterfaceProfile.BlockTransform =>
        if (!hasBoundary(BoundarySemantics.Block))
          issues += ConformanceIssue(
            "interface-profile",
            "block-transform profile requires at least one block-boundary port"
          )
      case InterfaceProfile.FrameTransform =>
        if (!hasBoundary(BoundarySemantics.Frame))
          issues += ConformanceIssue(
            "interface-profile",
            "frame-transform profile requires a frame-boundary port"
          )
      case InterfaceProfile.FormatBoundary =>
        val hasFormatBytes = contract.ports.exists {
          _.payload match {
            case PayloadType.Bytes(_, Some(_)) => true
            case PayloadType.Legacy(
                  _: modularhwcomp.manifest.FormatByteDomain) => true
            case _ => false
          }
        }
        if (!hasFormatBytes)
          issues += ConformanceIssue(
            "interface-profile",
            "format-boundary profile requires a byte port with an exact format identity"
          )
      case InterfaceProfile.AddressedStore =>
        val addressed = hasBoundary(BoundarySemantics.Addressed) || contract.ports.exists(
          _.semantics.ordering == OrderingSemantics.ExplicitAddress
        )
        if (!addressed)
          issues += ConformanceIssue(
            "interface-profile",
            "addressed-store profile requires addressed boundary or ordering semantics"
          )
      case InterfaceProfile.ProtocolControl =>
        if (!hasRole(PortRole.Configuration) && !hasRole(PortRole.Status))
          issues += ConformanceIssue(
            "interface-profile",
            "protocol-control profile requires a configuration or status port"
          )
    }

    issues.result()
  }

  private def isWorkspaceRelative(path: String): Boolean = {
    val components = Option(path).getOrElse("").split("/").toVector
    path != null && path.nonEmpty && !path.startsWith("/") &&
      !components.contains("..") && !components.contains("")
  }
}
/** One concrete direct edge used to teach or check module composition. */
final case class ContributorCompositionEdge(
    producer: ModuleContract,
    outputName: String,
    consumer: ModuleContract,
    inputName: String,
    rationale: String
) {
  require(outputName.nonEmpty, "worked-example output name cannot be empty")
  require(inputName.nonEmpty, "worked-example input name cannot be empty")
  require(rationale.trim.nonEmpty, "worked-example edge rationale is required")
}

/**
  * A contributor-facing example that binds a real reusable RTL primitive to
  * its native contract, functional/oracle evidence, post-route evidence, and
  * both sides of the strict composition rule.
  *
  * `acceptedEdge` is directly connectable. `rejectedEdge` intentionally uses
  * a same-width but semantically different payload so contributors can see
  * why width matching alone is not sufficient.
  */
final case class ContributorWorkedExample(
    id: String,
    lesson: String,
    submission: ContributorSubmission,
    stage: QualificationStage,
    acceptedEdge: ContributorCompositionEdge,
    rejectedEdge: ContributorCompositionEdge
) {
  require(id.trim.nonEmpty, "worked-example id cannot be empty")
  require(lesson.trim.nonEmpty, "worked-example lesson cannot be empty")
}

/**
  * Three executable publication examples spanning storage, bounded-lossy
  * arithmetic, and exact coding. These are examples of contributing one
  * reusable primitive; they are not three new compressor pipelines.
  */
object ContributorWorkedExamples {
  import RuntimeConformanceObligation._

  private val targetPart = "xcv80-lsva4737-2MHP-e-S"

  private def edgeCompatibility(
      edge: ContributorCompositionEdge
  ): Either[ConformanceIssue, TypeCompatibility] = {
    for {
      output <- edge.producer.outputs.find(_.name == edge.outputName).toRight(
        ConformanceIssue(
          "worked-example-output",
          s"${edge.producer.identity} has no output named ${edge.outputName}"
        )
      )
      input <- edge.consumer.inputs.find(_.name == edge.inputName).toRight(
        ConformanceIssue(
          "worked-example-input",
          s"${edge.consumer.identity} has no input named ${edge.inputName}"
        )
      )
    } yield TypeCompatibility.ports(output, input)
  }

  /** Validate contract evidence and the declared positive/negative edges. */
  def validate(example: ContributorWorkedExample): Vector[ConformanceIssue] = {
    val issues = Vector.newBuilder[ConformanceIssue]
    ContributorConformance.validate(
      example.submission,
      example.stage
    ).foreach(issues += _)

    if (example.acceptedEdge.producer.identity !=
        example.submission.entry.contract.identity)
      issues += ConformanceIssue(
        "worked-example-subject",
        "accepted edge must be produced by the submitted module contract"
      )

    edgeCompatibility(example.acceptedEdge) match {
      case Right(TypeCompatibility.Direct) =>
      case Right(other) =>
        issues += ConformanceIssue(
          "worked-example-accepted-edge",
          s"declared accepted edge is not direct: $other"
        )
      case Left(issue) => issues += issue
    }

    edgeCompatibility(example.rejectedEdge) match {
      case Right(TypeCompatibility.Direct) =>
        issues += ConformanceIssue(
          "worked-example-rejected-edge",
          "declared rejected edge is directly connectable"
        )
      case Right(_) =>
      case Left(issue) => issues += issue
    }

    issues.result()
  }

  private val fifoUInt32 = StorageContracts.synchronousScalarFifo(
    ScalarFormat.UInt(32),
    boundary = BoundarySemantics.Frame,
    entries = 64,
    responseDepth = 3,
    useExplicitBlockRam = true
  )
  private val fifoBinary32 = StorageContracts.synchronousScalarFifo(
    ScalarFormat.binary32,
    boundary = BoundarySemantics.Frame,
    entries = 64,
    responseDepth = 3,
    useExplicitBlockRam = true
  )

  val storage: ContributorWorkedExample = ContributorWorkedExample(
    id = "storage.scalar-fifo.uint32",
    lesson =
      "Storage is datatype-transparent internally, but its public edge still " +
        "preserves the exact ScalarFormat and frame boundary.",
    submission = ContributorSubmission(
      RegistryEntry(fifoUInt32),
      ContributorEvidence(
        owner = "modularhwcomp",
        sourcePath =
          "hardware_modules_scala/src/main/scala/modularhwcomp/infrastructure/" +
            "SynchronousScalarFifo.scala",
        testPath =
          "hardware_modules_scala/src/test/scala/modularhwcomp/infrastructure/" +
            "SynchronousScalarFifoSpec.scala",
        conformanceCasePath =
          "hardware_modules_scala/src/test/scala/modularhwcomp/manifest/" +
            "StorageNativeContractsSpec.scala",
        parameterSets = Vector("uint32-frame-64x32-explicit-block-ram"),
        semanticOracle = Some(
          "hardware_modules_scala/src/test/scala/modularhwcomp/infrastructure/" +
            "SynchronousScalarFifoSpec.scala"
        ),
        inverseRoundTripTest = Some("SynchronousScalarFifoSpec"),
        verifiesBackpressure = true,
        verifiesMalformedInput = false,
        verifiesNegativeComposition = true,
        verifiedRuntimeObligations = Set(
          StablePayloadUnderStall,
          ResetEpochRecovery,
          CanonicalFrameLifecycle,
          ExactInverseRoundTrip,
          RejectedInvalidComposition
        ),
        physical = Some(PhysicalEvidence(
          targetPart = targetPart,
          targetMHz = 300.03000300030004,
          achievedMHz = 563.3802816901408,
          timingReport =
            "vivado_hardware_module_test/results/" +
              "sz3_explicit_unpredictable_queue_300mhz_20260812/" +
              "characterization_results.csv",
          utilizationReport =
            "vivado_hardware_module_test/results/" +
              "sz3_explicit_unpredictable_queue_300mhz_20260812/" +
              "characterization_results.csv"
        ))
      )
    ),
    stage = QualificationStage.PhysicallyQualified,
    acceptedEdge = ContributorCompositionEdge(
      fifoUInt32, "deq", fifoUInt32, "enq",
      "identical UInt32 frame-scoped FIFO endpoints compose directly"
    ),
    rejectedEdge = ContributorCompositionEdge(
      fifoUInt32, "deq", fifoBinary32, "enq",
      "UInt32 and binary32 require an explicit semantic conversion or bit cast"
    )
  )

  private val zeroAnchorQuantizer =
    BoundedLossyQuantizationContracts.zeroAnchorBlockQuantizer(
      ScalarFormat.UInt(16), maxBlockSize = 64, parallelLanes = 8)
  private val zeroAnchorDequantizer =
    BoundedLossyQuantizationContracts.zeroAnchorBlockDequantizer(
      ScalarFormat.UInt(16), maxBlockSize = 64, parallelLanes = 8)
  private val roundedStepDequantizer =
    BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
      ScalarFormat.UInt(16), maxBlockSize = 64, parallelLanes = 8)

  val quantization: ContributorWorkedExample = ContributorWorkedExample(
    id = "quantization.zero-anchor.uint16",
    lesson =
      "A bounded-lossy edge carries the quantizer profile as part of its type; " +
        "equal-width indices from another error model are not interchangeable.",
    submission = ContributorSubmission(
      RegistryEntry(zeroAnchorQuantizer),
      ContributorEvidence(
        owner = "modularhwcomp",
        sourcePath =
          "hardware_modules_scala/src/main/scala/modularhwcomp/quantization/" +
            "ZeroAnchorBlockCodec.scala",
        testPath =
          "hardware_modules_scala/src/test/scala/modularhwcomp/quantization/" +
            "ZeroAnchorBlockCodecSpec.scala",
        conformanceCasePath =
          "hardware_modules_scala/src/test/scala/modularhwcomp/manifest/" +
            "BoundedLossyQuantizationNativeGraphSpec.scala",
        parameterSets = Vector("uint16-block64-lanes8-error-bound-E"),
        semanticOracle = Some(
          "compressors/02_non_reference/QSM_simple_INT/" +
            "qsm_int_standalone_core.py"
        ),
        inverseRoundTripTest = Some(
          "QuantizedSparseMapSimpleIntDecompressorSpec"
        ),
        verifiesBackpressure = true,
        verifiesMalformedInput = false,
        verifiesNegativeComposition = true,
        verifiedRuntimeObligations = Set(
          StablePayloadUnderStall,
          ResetEpochRecovery,
          OrderedBlockLifecycle,
          BoundedErrorReconstruction,
          RejectedInvalidComposition
        ),
        physical = Some(PhysicalEvidence(
          targetPart = targetPart,
          targetMHz = 303.03030303030306,
          achievedMHz = 325.8390355164549,
          timingReport =
            "vivado_hardware_module_test/results/" +
              "qsm1_new_reusable_cores_303mhz_20260822/" +
              "characterization_results.csv",
          utilizationReport =
            "vivado_hardware_module_test/results/" +
              "qsm1_new_reusable_cores_303mhz_20260822/" +
              "characterization_results.csv"
        ))
      )
    ),
    stage = QualificationStage.PhysicallyQualified,
    acceptedEdge = ContributorCompositionEdge(
      zeroAnchorQuantizer, "out", zeroAnchorDequantizer, "in",
      "matched zero-anchor profiles share the same code-block meaning"
    ),
    rejectedEdge = ContributorCompositionEdge(
      zeroAnchorQuantizer, "out", roundedStepDequantizer, "in",
      "zero-anchor and block-minimum rounded-step indices have different meanings"
    )
  )

  private val exactPacker =
    ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(
      ScalarFormat.UInt(16), maxBlockSize = 64)
  private val exactUnpacker =
    ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
      ScalarFormat.UInt(16), maxBlockSize = 64)
  private val zeroAnchorUnpacker =
    ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
      ScalarFormat.UInt(16),
      maxBlockSize = 64,
      codeMeaning =
        ExactBlockBitPackingContracts.zeroAnchorAbsoluteErrorIndexMeaning,
      baseMeaning = ExactBlockBitPackingContracts.zeroAnchorBaseMeaning
    )

  val coding: ContributorWorkedExample = ContributorWorkedExample(
    id = "coding.serial-fixed-width-packer.uint16",
    lesson =
      "Packed records preserve bit order, base meaning, and code meaning; the " +
        "same physical width does not erase those format parameters.",
    submission = ContributorSubmission(
      RegistryEntry(exactPacker),
      ContributorEvidence(
        owner = "modularhwcomp",
        sourcePath =
          "hardware_modules_scala/src/main/scala/modularhwcomp/coding/" +
            "SerialFixedWidthBlockPacker.scala",
        testPath =
          "hardware_modules_scala/src/test/scala/modularhwcomp/coding/" +
            "SerialFixedWidthBlockPackerSpec.scala",
        conformanceCasePath =
          "hardware_modules_scala/src/test/scala/modularhwcomp/manifest/" +
            "ExactBlockBitPackingNativeGraphSpec.scala",
        parameterSets = Vector("uint16-block64-exact-minimum-offset"),
        semanticOracle = Some(
          "hardware_modules_scala/src/test/scala/modularhwcomp/testutil/" +
            "BlockForBitpackGolden.scala"
        ),
        inverseRoundTripTest = Some("ExactBlockBitPackingNativeGraphSpec"),
        verifiesBackpressure = true,
        verifiesMalformedInput = false,
        verifiesNegativeComposition = true,
        verifiedRuntimeObligations = Set(
          StablePayloadUnderStall,
          ResetEpochRecovery,
          OrderedBlockLifecycle,
          ExactInverseRoundTrip,
          RejectedInvalidComposition
        ),
        physical = Some(PhysicalEvidence(
          targetPart = targetPart,
          targetMHz = 303.03030303030306,
          achievedMHz = 444.64206313917305,
          timingReport =
            "vivado_hardware_module_test/results/" +
              "qsm1_new_reusable_cores_303mhz_20260822/" +
              "characterization_results.csv",
          utilizationReport =
            "vivado_hardware_module_test/results/" +
              "qsm1_new_reusable_cores_303mhz_20260822/" +
              "characterization_results.csv"
        ))
      )
    ),
    stage = QualificationStage.PhysicallyQualified,
    acceptedEdge = ContributorCompositionEdge(
      exactPacker, "out", exactUnpacker, "in",
      "matching minimum-offset packed records compose directly"
    ),
    rejectedEdge = ContributorCompositionEdge(
      exactPacker, "out", zeroAnchorUnpacker, "in",
      "minimum-offset and zero-anchor packed records use different semantics"
    )
  )

  val all: Vector[ContributorWorkedExample] =
    Vector(storage, quantization, coding)
}
