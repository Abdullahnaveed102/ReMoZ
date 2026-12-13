/*
 * ReMoZ | manifest | EarlyTerminatingCheckedUnsignedProductToSigned64NativeContractsSpec
 *
 * - Remain payload-compatible with the fixed-64 baseline.
 * - Declare a distinct exact generic beat-transform identity.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the variable-latency policy without changing arithmetic semantics. */
class EarlyTerminatingCheckedUnsignedProductToSigned64NativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native early-terminating checked-product contract"

  private val contract =
    EarlyTerminatingCheckedUnsignedProductToSigned64Contracts.reconstructor
  private val baseline =
    IterativeCheckedUnsignedProductToSigned64Contracts.reconstructor

  private def input(c: ModuleContract): PortContract =
    c.inputs.find(_.name == "in").getOrElse(fail("missing input"))

  private def output(c: ModuleContract): PortContract =
    c.outputs.find(_.name == "out").getOrElse(fail("missing output"))

  it should "remain payload-compatible with the fixed-64 baseline" in {
    assert(input(contract).payload ==
      IterativeCheckedUnsignedProductToSigned64Contracts.requestPayload)
    assert(output(contract).payload ==
      IterativeCheckedUnsignedProductToSigned64Contracts.resultPayload)
    assert(TypeCompatibility.payload(
      input(contract).payload,
      input(baseline).payload
    ) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      output(contract).payload,
      output(baseline).payload
    ) == TypeCompatibility.Direct)
  }

  it should "declare a distinct exact generic beat-transform identity" in {
    assert(contract.schema.revision == SchemaRevision(1, 6))
    assert(contract.contractRevision == SchemaRevision(1, 0))
    assert(contract.identity ==
      EarlyTerminatingCheckedUnsignedProductToSigned64Contracts.identity)
    assert(contract.identity != baseline.identity)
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
    assert(CategoryContractPolicy.validate(contract).isEmpty)
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(baseline),
      RegistryEntry(contract)
    )).isRight)
  }

  it should "lock the bounded code-length timing and terminal phase" in {
    val request = input(contract).description.toLowerCase
    val result = output(contract).description.toLowerCase
    Vector(
      "max(1, bitlength(code))",
      "one-bit shift/add iteration clocks",
      "code zero therefore executes one iteration",
      "maximum iteration count is 64",
      "one registered final-validation clock",
      "no combinational 64-by-64 multiplier"
    ).foreach(phrase => assert(request.contains(phrase), phrase + ": " + request))
    Vector(
      "max(1, bitlength(code))+1 clocks",
      "step zero becomes visible in the next registered result cycle",
      "bit-stable under arbitrary backpressure",
      "retirement cannot accept a replacement",
      "latency depends only on the public code bit length"
    ).foreach(phrase => assert(result.contains(phrase), phrase + ": " + result))
  }

  it should "preserve both checked arithmetic failures and claim boundaries" in {
    val result = output(contract).description.toLowerCase
    Vector(
      "full mathematical unsigned product",
      "at most 2^63-1",
      "signed-65 arithmetic",
      "checked against [-2^63,2^63-1]",
      "canonical-zero value",
      "arithmeticoverflow",
      "unsupportedconfig",
      "no inverse",
      "no quantization",
      "compression",
      "format",
      "whole-block",
      "raw-fallback claim"
    ).foreach(phrase => assert(result.contains(phrase), phrase + ": " + result))
  }
}
