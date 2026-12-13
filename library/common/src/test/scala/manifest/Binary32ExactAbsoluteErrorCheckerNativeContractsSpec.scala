/*
 * ReMoZ | manifest | Binary32ExactAbsoluteErrorCheckerNativeContractsSpec
 *
 * - Match every physical request and result field.
 * - Model one internally reserved request and one backpressured result.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{
  ModuleInstanceIdentity,
  ModuleRegistry,
  RegistryEntry
}
import modularhwcomp.manifest.schema._
import modularhwcomp.quantization.{
  Binary32AbsoluteErrorCheckRequest,
  Binary32AbsoluteErrorCheckResult
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the standalone native contract of the exact proof checker. */
class Binary32ExactAbsoluteErrorCheckerNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native binary32 exact absolute-error checker contract"

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing request input"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing proof result"))

  it should "match every physical request and result field" in {
    val contract = Binary32ExactAbsoluteErrorCheckerContracts.checker
    val rtlRequest = new Binary32AbsoluteErrorCheckRequest
    val rtlResult = new Binary32AbsoluteErrorCheckResult
    val expectedRequest = PayloadType.NumericRecord(
      Binary32ExactAbsoluteErrorCheckerContracts.requestSchema,
      Vector(
        NumericRecordField("original_bits", ScalarFormat.binary32),
        NumericRecordField("reconstructed_bits", ScalarFormat.binary32),
        NumericRecordField("error_bound_bits", ScalarFormat.binary32)
      )
    )
    val expectedResult = PayloadType.NumericRecord(
      Binary32ExactAbsoluteErrorCheckerContracts.resultSchema,
      Vector(
        NumericRecordField("proof_valid", ScalarFormat.UInt(1)),
        NumericRecordField("pass", ScalarFormat.UInt(1)),
        NumericRecordField("status", ScalarFormat.UInt(4))
      )
    )

    assert(rtlRequest.elements.keySet ==
      Set("originalBits", "reconstructedBits", "errorBoundBits"))
    assert(rtlRequest.originalBits.getWidth == 32)
    assert(rtlRequest.reconstructedBits.getWidth == 32)
    assert(rtlRequest.errorBoundBits.getWidth == 32)
    assert(rtlResult.elements.keySet == Set("proofValid", "pass", "status"))
    assert(rtlResult.proofValid.getWidth == 1)
    assert(rtlResult.pass.getWidth == 1)
    assert(rtlResult.status.getWidth ==
      Binary32ExactAbsoluteErrorCheckerContracts.streamStatusBits)

    assert(Binary32ExactAbsoluteErrorCheckerContracts.requestPayload ==
      expectedRequest)
    assert(Binary32ExactAbsoluteErrorCheckerContracts.resultPayload ==
      expectedResult)
    assert(input(contract).payload == expectedRequest)
    assert(output(contract).payload == expectedResult)
  }

  it should "model one internally reserved request and one backpressured result" in {
    val contract = Binary32ExactAbsoluteErrorCheckerContracts.checker
    val requestSemantics = PortSemantics(
      role = PortRole.Metadata,
      transfer = TransferProtocol.ReadyValid,
      boundary = BoundarySemantics.Beat,
      ordering = OrderingSemantics.InOrder
    )
    val resultSemantics = PortSemantics(
      role = PortRole.Status,
      transfer = TransferProtocol.ReadyValid,
      boundary = BoundarySemantics.Beat,
      ordering = OrderingSemantics.InOrder
    )

    assert(contract.schema.revision == SchemaRevision(1, 7))
    assert(contract.schema.capabilities.contains(
      ContractSchema.scopedNumericSemanticsCapability
    ))
    assert(contract.contractRevision == SchemaRevision(1, 2))
    assert(contract.identity ==
      Binary32ExactAbsoluteErrorCheckerContracts.identity)
    assert(contract.category == ModuleCategory.ProtocolController)
    assert(contract.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(contract.inputs.map(_.name) == Vector("in"))
    assert(contract.outputs.map(_.name) == Vector("out"))
    assert(input(contract).semantics == requestSemantics)
    assert(output(contract).semantics == resultSemantics)
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.elaborationParameters.isEmpty)
    assert(contract.numericOperationPolicy.nonEmpty)
    assert(contract.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)
  }

  it should "lock the asymmetric E and operand domains plus status precedence" in {
    val contract = Binary32ExactAbsoluteErrorCheckerContracts.checker
    val request = input(contract).description.toLowerCase
    val result = output(contract).description.toLowerCase

    Vector(
      "finite value of either sign, including zeros and subnormals",
      "positive finite nonzero",
      "may be normal or subnormal",
      "invalid e takes precedence",
      "no second request",
      "five-limb evaluation",
      "exactly ten busy clocks",
      "result retirement cannot accept a replacement request"
    ).foreach(phrase => assert(request.contains(phrase), phrase + ": " + request))

    Vector(
      "proof_valid is true",
      "pass is the exact predicate",
      "less than or equal to decoded(error_bound_bits)",
      "success",
      "errorboundviolation",
      "unsupportedconfig",
      "malformedstream",
      "internalerror",
      "both flags false"
    ).foreach(phrase => assert(result.contains(phrase), phrase + ": " + result))
  }

  it should "avoid codec-level and whole-block claims" in {
    val contract = Binary32ExactAbsoluteErrorCheckerContracts.checker
    val result = output(contract).description.toLowerCase

    Vector(
      "per-request proof",
      "no host floating-point operation",
      "rounding",
      "not a quantizer",
      "reconstruction stage",
      "compressor",
      "decompressor",
      "whole-block proof",
      "independent absolute-error compression guarantee"
    ).foreach(phrase => assert(result.contains(phrase), phrase + ": " + result))
    val policy = contract.numericOperationPolicy.getOrElse(
      fail("missing exact-predicate numeric policy")
    )
    val expectedDomains = Vector(
      ScopedNumericInputDomain(
        NumericFieldReference("in", "original_bits"),
        NumericInputDomain.Finite
      ),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "reconstructed_bits"),
        NumericInputDomain.Finite
      ),
      ScopedNumericInputDomain(
        NumericFieldReference("in", "error_bound_bits"),
        NumericInputDomain.PositiveFiniteNonzero
      )
    )
    val expectedResult = PredicateResultReference(
      proofValid = NumericFieldReference("out", "proof_valid"),
      predicate = NumericFieldReference("out", "pass"),
      status = NumericFieldReference("out", "status")
    )
    assert(policy.rounding == RoundingMode.Exact)
    assert(policy.nan == NaNPolicy.Reject)
    assert(policy.infinity == InfinityPolicy.Reject)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.signedZero == SignedZeroPolicy.Reject)
    assert(policy.overflow == OverflowPolicy.NotApplicable)
    assert(policy.comparison == ComparisonPolicy.DecodedNumericOrder)
    assert(policy.intermediateFormat ==
      ScalarFormat.Fixed(320, 149, signed = false))
    assert(policy.errorGuarantee == ErrorGuarantee.PredicateExact)
    assert(policy.errorBoundSource.isEmpty)
    assert(policy.rejectEnforcement.contains(
      RejectEnforcement(statusOutput = Some("out"))
    ))
    assert(policy.correctlyRoundedDestination.isEmpty)
    assert(policy.inputDomains == expectedDomains)
    assert(policy.predicateResult.contains(expectedResult))
    assert(contract.inverse.isEmpty)
  }

  it should "provide a deterministic parameterless factory with distinct payload meanings" in {
    val first = Binary32ExactAbsoluteErrorCheckerContracts.checker
    val second = Binary32ExactAbsoluteErrorCheckerContracts.checker
    val firstInstance = ModuleInstanceIdentity.requireForContract("first", first)
    val secondInstance = ModuleInstanceIdentity.requireForContract("second", second)

    assert(first == second)
    assert(firstInstance.parameterSet.value == "none")
    assert(secondInstance.parameterSet.value == "none")
    assert(firstInstance.parameterSet.bindings.isEmpty)
    assert(secondInstance.parameterSet.bindings.isEmpty)
    assert(firstInstance.module == secondInstance.module)
    assert(firstInstance != secondInstance)
    assert(TypeCompatibility.payload(input(first).payload, input(second).payload) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(output(first).payload, output(second).payload) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(input(first).payload, output(second).payload)
      .isInstanceOf[TypeCompatibility.Incompatible])
  }
}
