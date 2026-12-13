/*
 * ReMoZ | conformance | ContributorConformanceSpec
 *
 * - Accept complete evidence at every qualification stage.
 * - Allow exact format boundaries at block granularity.
 */

package modularhwcomp.conformance

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{
  CorrectnessClass,
  ReuseScope,
  Signed64DyadicToBinary32RneContracts,
  StallBehavior,
  StateScope
}
import modularhwcomp.manifest.registry.RegistryEntry
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class ContributorConformanceSpec extends AnyFlatSpec {
  behavior of "ContributorConformance"

  import RuntimeConformanceObligation._

  private val compressorId = ModuleIdentity.requireValid("example.codec.compressor")
  private val inverseId = ModuleIdentity.requireValid("example.codec.decompressor")

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private val contract = ModuleContract(
    identity = compressorId,
    displayName = "Example compressor",
    schema = ContractSchema.moduleContract,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract(
        "in",
        PortDirection.Input,
        PayloadType.Scalar(ScalarFormat.SInt(32)),
        frameData,
        "signed input samples"
      ),
      PortContract(
        "out",
        PortDirection.Output,
        PayloadType.Bytes(1, Some("example.encoded-frame")),
        frameData,
        "encoded output bytes"
      )
    ),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(inverseId),
    reuseScope = ReuseScope.FormatBoundary("example")
  )

  private val completeEvidence = ContributorEvidence(
    owner = "example-lab",
    sourcePath = "src/main/scala/example/ExampleCompressor.scala",
    testPath = "src/test/scala/example/ExampleCompressorSpec.scala",
    conformanceCasePath = "conformance/cases/example.codec.compressor.json",
    parameterSets = Vector("int32-default"),
    semanticOracle = Some("software/example_codec.py"),
    inverseRoundTripTest = Some("ExampleCodecRoundTripSpec"),
    verifiesBackpressure = true,
    verifiesMalformedInput = true,
    verifiesNegativeComposition = true,
    verifiedRuntimeObligations = Set(
      StablePayloadUnderStall,
      ResetEpochRecovery,
      CanonicalFrameLifecycle,
      MalformedInputRecovery,
      ExactInverseRoundTrip,
      RejectedInvalidComposition
    ),
    physical = Some(PhysicalEvidence(
      targetPart = "xcvu9p-flga2104-2L-e",
      targetMHz = 300.0,
      achievedMHz = 325.0,
      timingReport = "evaluation/results/example/timing.rpt",
      utilizationReport = "evaluation/results/example/utilization.rpt"
    )),
    selectionRationale = Some("selected for the bounded-area example workload")
  )

  it should "accept complete evidence at every qualification stage" in {
    val submission = ContributorSubmission(RegistryEntry(contract), completeEvidence)

    assert(ContributorConformance.validate(
      submission,
      QualificationStage.Functional
    ).isEmpty)
    assert(ContributorConformance.validate(
      submission,
      QualificationStage.Interoperable
    ).isEmpty)
    assert(ContributorConformance.validate(
      submission,
      QualificationStage.PhysicallyQualified
    ).isEmpty)
    assert(ContributorConformance.validate(
      submission,
      QualificationStage.ProductionSelected
    ).isEmpty)
  }

  it should "allow exact format boundaries at block granularity" in {
    val blockContract = contract.copy(
      ports = contract.ports.map(port =>
        port.copy(semantics = port.semantics.copy(boundary = BoundarySemantics.Block))
      )
    )
    val issues = ContributorConformance.validate(
      ContributorSubmission(
        RegistryEntry(blockContract),
        completeEvidence
      ),
      QualificationStage.Functional
    )

    assert(issues.isEmpty)
  }

  it should "identify missing protocol, inverse, and malformed-input evidence" in {
    val incomplete = completeEvidence.copy(
      inverseRoundTripTest = None,
      verifiesBackpressure = false,
      verifiesMalformedInput = false,
      verifiesNegativeComposition = false,
      verifiedRuntimeObligations = Set.empty
    )
    val issues = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), incomplete),
      QualificationStage.Interoperable
    )
    val codes = issues.map(_.code).toSet

    assert(codes.contains("backpressure"))
    assert(codes.contains("inverse-round-trip"))
    assert(codes.contains("malformed-input"))
    assert(codes.contains("negative-composition"))
    assert(codes.exists(_.startsWith("runtime-obligation-")))
  }

  it should "derive precise runtime obligations from public contract semantics" in {
    assert(ContributorConformance.requiredRuntimeObligations(contract) == Set(
      StablePayloadUnderStall,
      ResetEpochRecovery,
      CanonicalFrameLifecycle,
      MalformedInputRecovery,
      ExactInverseRoundTrip,
      RejectedInvalidComposition
    ))

    val statelessBeat = contract.copy(
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = contract.ports.map(port => port.copy(
        payload = PayloadType.Scalar(ScalarFormat.SInt(32)),
        semantics = port.semantics.copy(boundary = BoundarySemantics.Beat)
      )),
      stateScope = StateScope.Stateless,
      inverse = None
    )
    assert(ContributorConformance.requiredRuntimeObligations(statelessBeat) == Set(
      StablePayloadUnderStall,
      RejectedInvalidComposition
    ))
  }

  it should "reject a generic evidence claim that omits one derived obligation" in {
    val incomplete = completeEvidence.copy(
      verifiedRuntimeObligations = completeEvidence.verifiedRuntimeObligations -
        ResetEpochRecovery
    )
    val issues = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), incomplete),
      QualificationStage.Interoperable
    )

    assert(issues.map(_.code).contains(
      "runtime-obligation-reset-epoch-recovery"))
  }

  it should "enforce the project frequency floor for physical qualification" in {
    val slow = completeEvidence.copy(physical = completeEvidence.physical.map(
      _.copy(targetMHz = 249.0, achievedMHz = 275.0)
    ))
    val issues = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), slow),
      QualificationStage.PhysicallyQualified
    )

    assert(issues.exists(_.code == "frequency-target"))
  }

  it should "derive the published U280 and V80 frequency floors from the exact part" in {
    val u280AtFloor = completeEvidence.copy(physical = completeEvidence.physical.map(
      _.copy(
        targetPart = ContributorConformance.u280Part,
        targetMHz = 250.0,
        achievedMHz = 250.0
      )
    ))
    assert(ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), u280AtFloor),
      QualificationStage.PhysicallyQualified
    ).isEmpty)

    val u280BelowFloor = u280AtFloor.copy(physical = u280AtFloor.physical.map(
      _.copy(targetMHz = 249.0, achievedMHz = 260.0)
    ))
    assert(ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), u280BelowFloor),
      QualificationStage.PhysicallyQualified
    ).exists(_.code == "frequency-target"))

    val v80AtFloor = u280AtFloor.copy(physical = u280AtFloor.physical.map(
      _.copy(
        targetPart = ContributorConformance.v80Part,
        targetMHz = 250.0,
        achievedMHz = 250.0
      )
    ))
    assert(ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), v80AtFloor),
      QualificationStage.PhysicallyQualified
    ).isEmpty)

    val v80BelowFloor = v80AtFloor.copy(physical = v80AtFloor.physical.map(
      _.copy(targetMHz = 249.0, achievedMHz = 300.0)
    ))
    assert(ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), v80BelowFloor),
      QualificationStage.PhysicallyQualified
    ).exists(_.code == "frequency-target"))

    // Selecting the stronger tier must not promote a 250 MHz route based only
    // on an estimated achieved frequency above 300 MHz.
    assert(ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), v80AtFloor),
      QualificationStage.PhysicallyQualified,
      ContributorConformance.highPerformanceQualificationMHz
    ).exists(_.code == "frequency-target"))

    val unknownBelowDefault = u280AtFloor.copy(physical = u280AtFloor.physical.map(
      _.copy(targetPart = "xc-example-unknown", targetMHz = 250.0, achievedMHz = 300.0)
    ))
    assert(ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), unknownBelowDefault),
      QualificationStage.PhysicallyQualified
    ).exists(_.code == "frequency-target"))
  }

  it should "reject non-finite physical timing evidence" in {
    val nanTarget = completeEvidence.copy(physical = completeEvidence.physical.map(
      _.copy(targetMHz = Double.NaN)
    ))
    val nanIssues = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), nanTarget),
      QualificationStage.PhysicallyQualified
    )

    assert(nanIssues.exists(_.code == "frequency-target"))

    val infiniteAchieved = completeEvidence.copy(physical = completeEvidence.physical.map(
      _.copy(achievedMHz = Double.PositiveInfinity)
    ))
    val infiniteIssues = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), infiniteAchieved),
      QualificationStage.PhysicallyQualified
    )

    assert(infiniteIssues.exists(_.code == "timing-closure"))
  }

  it should "reject unsafe contributor paths" in {
    val unsafe = completeEvidence.copy(sourcePath = "../outside/Codec.scala")
    val issues = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(contract), unsafe),
      QualificationStage.Functional
    )

    assert(issues.exists(_.code == "source-path"))
  }

  it should "accept schema 1.7 contributions and reject unknown required capabilities" in {
    val schema17 = Signed64DyadicToBinary32RneContracts.converter
    val accepted = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(schema17), completeEvidence),
      QualificationStage.Proposed
    )
    assert(accepted.isEmpty, accepted.mkString(", "))

    val unsupported = schema17.copy(schema = schema17.schema.copy(
      capabilities = schema17.schema.capabilities +
        "example.capability.unknown-numeric-semantics"
    ))
    val issues = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(unsupported), completeEvidence),
      QualificationStage.Proposed
    )
    assert(issues.exists(_.code == "schema"))
  }
  it should "publish three physically qualified examples from distinct categories" in {
    val examples = ContributorWorkedExamples.all

    assert(examples.size == 3)
    assert(examples.map(_.id).distinct.size == examples.size)
    assert(examples.map(_.submission.entry.contract.category).toSet == Set(
      ModuleCategory.StorageBuffering,
      ModuleCategory.QuantizationTransform,
      ModuleCategory.BitstreamEntropy
    ))
    examples.foreach { example =>
      val issues = ContributorWorkedExamples.validate(example)
      assert(issues.isEmpty, s"${example.id}: ${issues.mkString(", ")}")
      assert(example.stage == QualificationStage.PhysicallyQualified)
      assert(example.submission.evidence.physical.exists(physical =>
        physical.targetMHz >= ContributorConformance.minimumMHzForPart(
          physical.targetPart)))
    }
  }

  it should "make every worked example teach one direct and one rejected edge" in {
    ContributorWorkedExamples.all.foreach { example =>
      val accepted = example.acceptedEdge
      val rejected = example.rejectedEdge
      val acceptedOutput = accepted.producer.outputs.find(
        _.name == accepted.outputName).getOrElse(fail(accepted.rationale))
      val acceptedInput = accepted.consumer.inputs.find(
        _.name == accepted.inputName).getOrElse(fail(accepted.rationale))
      val rejectedOutput = rejected.producer.outputs.find(
        _.name == rejected.outputName).getOrElse(fail(rejected.rationale))
      val rejectedInput = rejected.consumer.inputs.find(
        _.name == rejected.inputName).getOrElse(fail(rejected.rationale))

      assert(TypeCompatibility.ports(acceptedOutput, acceptedInput) ==
        TypeCompatibility.Direct, accepted.rationale)
      assert(TypeCompatibility.ports(rejectedOutput, rejectedInput) !=
        TypeCompatibility.Direct, rejected.rationale)
    }
  }

  it should "reject mislabeled worked-example composition edges" in {
    val example = ContributorWorkedExamples.storage
    val invalidAccepted = example.copy(acceptedEdge = example.rejectedEdge)
    val invalidRejected = example.copy(rejectedEdge = example.acceptedEdge)

    assert(ContributorWorkedExamples.validate(invalidAccepted).exists(
      _.code == "worked-example-accepted-edge"))
    assert(ContributorWorkedExamples.validate(invalidRejected).exists(
      _.code == "worked-example-rejected-edge"))
  }
}
