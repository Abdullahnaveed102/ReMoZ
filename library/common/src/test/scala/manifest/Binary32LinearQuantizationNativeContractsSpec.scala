/*
 * ReMoZ | manifest | Binary32LinearQuantizationNativeContractsSpec
 *
 * - Publish a reciprocal generic pair with typed numeric domains.
 * - Expose the quotient rounding point rather than overclaiming.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks reusable linear quantization boundaries and their ordered rounding. */
class Binary32LinearQuantizationNativeContractsSpec extends AnyFlatSpec {
  behavior of "binary32 linear quantization contracts"

  it should "publish a reciprocal generic pair with typed numeric domains" in {
    val pair = Vector(
      Binary32LinearQuantizationContracts.quantizer,
      Binary32LinearQuantizationContracts.dequantizer)
    pair.foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.category == ModuleCategory.QuantizationTransform)
      assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(Binary32LinearQuantizationContracts.quantizer.inverse.contains(
      Binary32LinearQuantizationContracts.dequantizerIdentity))
    assert(Binary32LinearQuantizationContracts.dequantizer.inverse.contains(
      Binary32LinearQuantizationContracts.quantizerIdentity))
    assert(ModuleRegistry.build(pair.map(RegistryEntry(_))).isRight)
  }

  it should "expose the quotient rounding point rather than overclaiming" in {
    val quantizer = Binary32LinearQuantizationContracts.quantizer
    assert(quantizer.numericOperationPolicy.get.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "quotient_bits")))
    assert(quantizer.ports.last.description.contains("nearest/ties-away"))
    val dequantizer = Binary32LinearQuantizationContracts.dequantizer
    assert(dequantizer.numericOperationPolicy.get.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "coefficient_bits")))
    assert(dequantizer.ports.last.description.contains("separately rounding"))
  }
}
