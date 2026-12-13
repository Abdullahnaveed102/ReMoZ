/*
 * ReMoZ | conformance | PublishedContributorExampleSpec
 *
 * - Register the reciprocal native contracts and accept physical evidence.
 * - Remain physically qualified rather than production selected.
 */

package modularhwcomp.conformance

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.ScalarFormatTransportContracts
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Binds the published binary16 serializer contributor record to the actual
  * native contract.  The JSON publication artifact is independently checked by
  * evaluation/tests/validate_contributor_submission_example.py.
  */
class PublishedContributorExampleSpec extends AnyFlatSpec {
  behavior of "the published contributor conformance example"

  import RuntimeConformanceObligation._

  private val serializer =
    ScalarFormatTransportContracts.serializer(ScalarFormat.binary16)
  private val parser =
    ScalarFormatTransportContracts.parser(ScalarFormat.binary16)

  private val evidence = ContributorEvidence(
    owner = "modularhwcomp",
    sourcePath =
      "hardware_modules_scala/src/main/scala/modularhwcomp/adapters/" +
        "ScalarFormatLittleEndian.scala",
    testPath =
      "hardware_modules_scala/src/test/scala/modularhwcomp/adapters/" +
        "ScalarFormatLittleEndianSpec.scala",
    conformanceCasePath =
      "evaluation/conformance/cases/" +
        "scalar_format_little_endian_serializer_binary16.json",
    parameterSets = Vector("binary16-lane1"),
    semanticOracle =
      Some("evaluation/reference/scalar_format_little_endian.py"),
    inverseRoundTripTest = Some("ScalarFormatLittleEndianSpec"),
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
      targetPart = "xcv80-lsva4737-2MHP-e-S",
      targetMHz = 400.0,
      achievedMHz = 782.4726134585289,
      timingReport =
        "vivado_hardware_module_test/results/" +
          "typed_lz4_reusable_closure_20260829/" +
          "characterization_results.csv",
      utilizationReport =
        "vivado_hardware_module_test/results/" +
          "typed_lz4_reusable_closure_20260829/" +
          "characterization_results.csv"
    ))
  )

  it should "register the reciprocal native contracts and accept physical evidence" in {
    val registry = ModuleRegistry.build(Seq(
      RegistryEntry(serializer),
      RegistryEntry(parser)
    )).fold(
      issues => fail(issues.mkString("; ")),
      identity
    )

    assert(registry.connect(
      ScalarFormatTransportContracts.serializerIdentity,
      "out",
      ScalarFormatTransportContracts.parserIdentity,
      "in"
    ).isRight)

    val issues = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(serializer), evidence),
      QualificationStage.PhysicallyQualified
    )
    assert(issues.isEmpty, issues.mkString("; "))
  }

  it should "remain physically qualified rather than production selected" in {
    val issues = ContributorConformance.validate(
      ContributorSubmission(RegistryEntry(serializer), evidence),
      QualificationStage.ProductionSelected
    )

    assert(issues.map(_.code) == Vector("selection-rationale"))
  }
}
