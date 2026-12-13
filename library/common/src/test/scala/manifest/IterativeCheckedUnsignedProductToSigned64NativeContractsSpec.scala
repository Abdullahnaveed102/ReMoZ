/*
 * ReMoZ | manifest | IterativeCheckedUnsignedProductToSigned64NativeContractsSpec
 *
 * - Match every physical request and result field.
 * - Model the one-entry iterative reservation and exact turnover.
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
  CheckedUnsignedProductToSigned64Request,
  CheckedUnsignedProductToSigned64Result
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native record, timing, and checked-failure semantics. */
class IterativeCheckedUnsignedProductToSigned64NativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native iterative checked unsigned-product to signed64 contract"

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing request input"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing result output"))

  it should "match every physical request and result field" in {
    val contract =
      IterativeCheckedUnsignedProductToSigned64Contracts.reconstructor
    val rtlRequest = new CheckedUnsignedProductToSigned64Request
    val rtlResult = new CheckedUnsignedProductToSigned64Result
    val expectedRequest = PayloadType.NumericRecord(
      IterativeCheckedUnsignedProductToSigned64Contracts.requestSchema,
      Vector(
        NumericRecordField("base", ScalarFormat.SInt(64)),
        NumericRecordField("code", ScalarFormat.UInt(64)),
        NumericRecordField("step", ScalarFormat.UInt(64))
      )
    )
    val expectedResult = PayloadType.NumericRecord(
      IterativeCheckedUnsignedProductToSigned64Contracts.resultSchema,
      Vector(
        NumericRecordField("success", ScalarFormat.UInt(1)),
        NumericRecordField("value", ScalarFormat.SInt(64)),
        NumericRecordField("status", ScalarFormat.UInt(4))
      )
    )

    assert(rtlRequest.elements.keySet == Set("base", "code", "step"))
    assert(rtlRequest.base.getWidth == 64)
    assert(rtlRequest.code.getWidth == 64)
    assert(rtlRequest.step.getWidth == 64)
    assert(rtlResult.elements.keySet == Set("success", "value", "status"))
    assert(rtlResult.success.getWidth == 1)
    assert(rtlResult.value.getWidth == 64)
    assert(rtlResult.status.getWidth ==
      IterativeCheckedUnsignedProductToSigned64Contracts.streamStatusBits)
    assert(IterativeCheckedUnsignedProductToSigned64Contracts.requestPayload ==
      expectedRequest)
    assert(IterativeCheckedUnsignedProductToSigned64Contracts.resultPayload ==
      expectedResult)
    assert(input(contract).payload == expectedRequest)
    assert(output(contract).payload == expectedResult)
  }

  it should "model the one-entry iterative reservation and exact turnover" in {
    val contract =
      IterativeCheckedUnsignedProductToSigned64Contracts.reconstructor
    val semantics = PortSemantics(
      role = PortRole.Data,
      transfer = TransferProtocol.ReadyValid,
      boundary = BoundarySemantics.Beat,
      ordering = OrderingSemantics.InOrder
    )

    assert(contract.schema.revision == SchemaRevision(1, 6))
    assert(contract.contractRevision == SchemaRevision(1, 1))
    assert(contract.identity ==
      IterativeCheckedUnsignedProductToSigned64Contracts.identity)
    assert(contract.inputs.map(_.name) == Vector("in"))
    assert(contract.outputs.map(_.name) == Vector("out"))
    assert(input(contract).semantics == semantics)
    assert(output(contract).semantics == semantics)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.elaborationParameters.isEmpty)
    assert(contract.numericOperationPolicy.isEmpty)
    assert(contract.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)
  }

  it should "lock the pipelined 65-cycle and step-zero timing without same-edge turnover" in {
    val contract =
      IterativeCheckedUnsignedProductToSigned64Contracts.reconstructor
    val request = input(contract).description.toLowerCase
    val result = output(contract).description.toLowerCase

    Vector(
      "step must be nonzero",
      "exactly 64 one-bit shift/add iteration clocks",
      "no combinational 64-by-64 multiplier",
      "one registered final-validation clock",
      "step zero skips iteration",
      "registered next-cycle unsupportedconfig"
    ).foreach(phrase => assert(request.contains(phrase), phrase + ": " + request))

    Vector(
      "nonzero-step result becomes visible exactly 65 clocks",
      "step zero becomes visible in the next registered result cycle",
      "stable registered ready/valid result",
      "bit-stable under arbitrary backpressure",
      "no second request is accepted",
      "retirement cannot accept a replacement request on the same edge"
    ).foreach(phrase => assert(result.contains(phrase), phrase + ": " + result))
  }

  it should "state both arithmetic checks and canonical failure results" in {
    val result = output(
      IterativeCheckedUnsignedProductToSigned64Contracts.reconstructor
    ).description.toLowerCase

    Vector(
      "full mathematical unsigned product",
      "at most 2^63-1",
      "signed-65 arithmetic",
      "checked against [-2^63,2^63-1] before narrowing",
      "success=true",
      "exact signed-64 value",
      "product-cap or final-add failure",
      "arithmeticoverflow",
      "step zero",
      "unsupportedconfig",
      "canonical-zero value"
    ).foreach(phrase => assert(result.contains(phrase), phrase + ": " + result))
  }

  it should "avoid inverse, codec, and standalone error-bound claims" in {
    val contract =
      IterativeCheckedUnsignedProductToSigned64Contracts.reconstructor
    val result = output(contract).description.toLowerCase

    assert(contract.inverse.isEmpty)
    assert(contract.numericOperationPolicy.isEmpty)
    Vector(
      "no inverse",
      "no quantization-error",
      "absolute- or relative-error",
      "ulp-bound",
      "compression",
      "decompression",
      "format",
      "whole-block proof",
      "raw-fallback claim"
    ).foreach(phrase => assert(result.contains(phrase), phrase + ": " + result))
  }

  it should "provide one deterministic parameterless and incompatible record pair" in {
    val first =
      IterativeCheckedUnsignedProductToSigned64Contracts.reconstructor
    val second =
      IterativeCheckedUnsignedProductToSigned64Contracts.reconstructor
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
