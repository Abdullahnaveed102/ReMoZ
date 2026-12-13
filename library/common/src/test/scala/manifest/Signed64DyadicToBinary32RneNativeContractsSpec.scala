/*
 * ReMoZ | manifest | Signed64DyadicToBinary32RneNativeContractsSpec
 *
 * - Publish the exact physical request and result records.
 * - Lock six-stage ready-valid pipeline reservation and turnover.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.{
  Signed64DyadicToBinary32RneRequest,
  Signed64DyadicToBinary32RneResult
}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{
  ModuleInstanceIdentity,
  ModuleRegistry,
  RegistryEntry
}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native representation and reservation boundary of the RNE unit. */
class Signed64DyadicToBinary32RneNativeContractsSpec extends AnyFlatSpec {
  behavior of "native signed64-dyadic to binary32 RNE contract"

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input in"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output out"))

  it should "publish the exact physical request and result records" in {
    val contract = Signed64DyadicToBinary32RneContracts.converter
    val expectedRequest = PayloadType.NumericRecord(
      Signed64DyadicToBinary32RneContracts.requestSchema,
      Vector(
        NumericRecordField("coefficient", ScalarFormat.SInt(64)),
        NumericRecordField("scale", ScalarFormat.SInt(9))
      )
    )
    val expectedResult = PayloadType.NumericRecord(
      Signed64DyadicToBinary32RneContracts.resultSchema,
      Vector(
        NumericRecordField("stored_bits", ScalarFormat.binary32),
        NumericRecordField("classification", ScalarFormat.UInt(2))
      )
    )

    assert(Signed64DyadicToBinary32RneContracts.requestPayload == expectedRequest)
    assert(Signed64DyadicToBinary32RneContracts.resultPayload == expectedResult)
    assert(input(contract).payload == expectedRequest)
    assert(output(contract).payload == expectedResult)

    val rtlRequest = new Signed64DyadicToBinary32RneRequest
    val rtlResult = new Signed64DyadicToBinary32RneResult
    assert(rtlRequest.elements.keySet == Set("coefficient", "scale"))
    assert(rtlRequest.coefficient.getWidth == 64)
    assert(rtlRequest.scale.getWidth == 9)
    assert(rtlResult.elements.keySet == Set("storedBits", "classification"))
    assert(rtlResult.storedBits.getWidth == 32)
    assert(rtlResult.classification.getWidth == 2)
  }

  it should "lock six-stage ready-valid pipeline reservation and turnover" in {
    val contract = Signed64DyadicToBinary32RneContracts.converter
    val semantics = PortSemantics(
      role = PortRole.Data,
      transfer = TransferProtocol.ReadyValid,
      boundary = BoundarySemantics.Beat,
      ordering = OrderingSemantics.InOrder
    )

    assert(contract.schema.revision == SchemaRevision(1, 7))
    assert(contract.schema.capabilities.contains(
      ContractSchema.scopedNumericSemanticsCapability
    ))
    assert(contract.contractRevision == SchemaRevision(1, 2))
    assert(contract.identity == Signed64DyadicToBinary32RneContracts.identity)
    assert(contract.inputs.map(_.name) == Vector("in"))
    assert(contract.outputs.map(_.name) == Vector("out"))
    assert(input(contract).semantics == semantics)
    assert(output(contract).semantics == semantics)
    assert(contract.category == ModuleCategory.InterfaceAdapter)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)

    val inDescription = input(contract).description.toLowerCase
    val outDescription = output(contract).description.toLowerCase
    assert(inDescription.contains("bare ready/valid request"))
    assert(inDescription.contains("six-stage pipeline"))
    assert(inDescription.contains("globally stalls"))
    assert(outDescription.contains("six registered stages"))
    assert(outDescription.contains("six advancing clocks"))
    assert(outDescription.contains("stable under arbitrary output backpressure"))
    assert(outDescription.contains("replacement request is accepted in the same cycle"))
  }

  it should "state the complete exact RNE mapping without a NaN output" in {
    val contract = Signed64DyadicToBinary32RneContracts.converter
    val inDescription = input(contract).description.toLowerCase
    val outDescription = output(contract).description.toLowerCase

    Vector(
      "coefficient times two raised to scale",
      "complete signed-64 domain [-2^63,2^63-1]",
      "complete signed-nine-bit domain [-256,255]"
    ).foreach(term => assert(inDescription.contains(term), term))

    Vector(
      "round-to-nearest, ties-to-even",
      "gradual underflow",
      "subnormal or signed zero",
      "overflow to signed infinity",
      "coefficient zero maps to positive zero",
      "zero=0",
      "subnormal=1",
      "finitenormal=2",
      "infinity=3",
      "no request can produce a nan"
    ).foreach(term => assert(outDescription.contains(term), term))
  }

  it should "make the non-codec policy boundary and lack of inverse explicit" in {
    val first = Signed64DyadicToBinary32RneContracts.converter
    val second = Signed64DyadicToBinary32RneContracts.converter
    val firstInstance = ModuleInstanceIdentity.requireForContract("first", first)
    val secondInstance = ModuleInstanceIdentity.requireForContract("second", second)
    val description = output(first).description.toLowerCase

    assert(first == second)
    assert(first.inverse.isEmpty)
    assert(first.elaborationParameters.isEmpty)
    val policy = first.numericOperationPolicy.getOrElse(
      fail("missing correctly-rounded numeric policy")
    )
    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.nan == NaNPolicy.NotApplicable)
    assert(policy.infinity == InfinityPolicy.NotApplicable)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.signedZero ==
      SignedZeroPolicy.ResultSignCanonicalExactZeroPositive)
    assert(policy.overflow == OverflowPolicy.ToInfinity)
    assert(policy.comparison == ComparisonPolicy.NotApplicable)
    assert(policy.intermediateFormat == ScalarFormat.SInt(64))
    assert(policy.errorGuarantee == ErrorGuarantee.CorrectlyRounded)
    assert(policy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "stored_bits")
    ))
    assert(policy.errorBoundSource.isEmpty)
    assert(policy.rejectEnforcement.isEmpty)
    assert(policy.inputDomains.isEmpty)
    assert(policy.predicateResult.isEmpty)
    assert(firstInstance.parameterSet.value == "none")
    assert(secondInstance.parameterSet.value == "none")
    assert(firstInstance.module == secondInstance.module)
    assert(firstInstance != secondInstance)
    Vector(
      "not exact-value preservation",
      "no independent absolute-error",
      "relative-error",
      "no unconditional finite ulp-distance claim",
      "quantization",
      "compression",
      "decompression",
      "raw-fallback claim"
    ).foreach(term => assert(description.contains(term), term))
  }

  it should "connect only records with the same representation meaning" in {
    val request = Signed64DyadicToBinary32RneContracts.requestPayload
    val result = Signed64DyadicToBinary32RneContracts.resultPayload

    assert(TypeCompatibility.payload(request, request) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(result, result) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(request, result)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(result, request)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      request,
      PayloadType.NumericRecord(
        Signed64DyadicToBinary32RneContracts.requestSchema,
        Vector(
          NumericRecordField("coefficient", ScalarFormat.SInt(64)),
          NumericRecordField("scale", ScalarFormat.SInt(8))
        )
      )
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }
}
