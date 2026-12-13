/*
 * ReMoZ | manifest | MixedPrecisionQuantizationNativeContractsSpec
 *
 * - Match its physical request and result.
 * - Publish exact ordered reusable arithmetic.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import modularhwcomp.quantization.{
  Binary32Binary64AbsoluteErrorCheckRequest,
  Binary32Binary64AbsoluteErrorCheckResult,
  Binary32SignedCoefficientScaleAddRequest,
  Binary32SignedCoefficientScaleAddResult
}
import org.scalatest.flatspec.AnyFlatSpec

/** Physical and semantic checks for reusable mixed-precision arithmetic. */
class MixedPrecisionQuantizationNativeContractsSpec extends AnyFlatSpec {
  behavior of "mixed-precision reconstruction native contract"

  it should "match its physical request and result" in {
    val request = new Binary32SignedCoefficientScaleAddRequest
    val result = new Binary32SignedCoefficientScaleAddResult
    assert(request.elements.keySet ==
      Set("predictionBits", "coefficient", "scaleBits"))
    assert(request.predictionBits.getWidth == 32)
    assert(request.coefficient.getWidth == 32)
    assert(request.scaleBits.getWidth == 64)
    assert(result.reconstructedBits.getWidth == 32)
    assert(result.exceptionFlags.getWidth == 5)
    assert(result.isValid.getWidth == 1)
    assert(Binary32SignedCoefficientScaleAddContracts.request.fields
      .map(_.format) ==
      Vector(ScalarFormat.binary32, ScalarFormat.SInt(32),
        ScalarFormat.binary64))
  }

  it should "publish exact ordered reusable arithmetic" in {
    val contract = Binary32SignedCoefficientScaleAddContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.numericOperationPolicy.get.intermediateFormat ==
      ScalarFormat.binary64)
    assert(contract.numericOperationPolicy.get.inputDomains.size == 2)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
    val text = contract.ports.map(_.description).mkString(" ").toLowerCase
    assert(text.contains("not fused"))
  }

  behavior of "mixed-precision absolute-error native contract"

  it should "match its physical request and status-bearing result" in {
    val request = new Binary32Binary64AbsoluteErrorCheckRequest
    val result = new Binary32Binary64AbsoluteErrorCheckResult
    assert(request.originalBits.getWidth == 32)
    assert(request.reconstructedBits.getWidth == 32)
    assert(request.errorBoundBits.getWidth == 64)
    assert(result.withinBound.getWidth == 1)
    assert(result.exceptionFlags.getWidth == 5)
    assert(result.isValid.getWidth == 1)
    assert(result.status.getWidth == 4)
  }

  it should "publish an exact reusable predicate and build jointly" in {
    val contract = Binary32Binary64AbsoluteErrorCheckerContracts.service
    assert(contract.category == ModuleCategory.ProtocolController)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.numericOperationPolicy.isEmpty)
    assert(contract.elaborationParameters.exists(binding =>
      binding.name == "predicate-order" &&
        binding.value.contains("binary32-subtract")))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
    assert(ModuleRegistry.build(Vector(
      RegistryEntry(Binary32SignedCoefficientScaleAddContracts.service),
      RegistryEntry(contract))).isRight)
  }
}
