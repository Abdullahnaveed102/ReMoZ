/*
 * ReMoZ | manifest | HpezBinary32InterpolationPredictorNativeContractsSpec
 *
 * - Match every physical request and result field.
 * - Publish one valid family-native prediction service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.families.hpez.{
  HpezBinary32PredictionRequest,
  HpezBinary32PredictionResult
}
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks HPEZ prediction records and the generic arithmetic binding. */
class HpezBinary32InterpolationPredictorNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "HPEZ binary32 interpolation predictor native contract"

  it should "match every physical request and result field" in {
    val request = new HpezBinary32PredictionRequest
    val result = new HpezBinary32PredictionResult
    assert(request.elements.keySet == Set(
      "originalBits", "kind", "operandBits", "frameStart", "frameEnd"))
    assert(result.elements.keySet == Set(
      "originalBits", "predictedBits", "arithmeticExceptionFlags",
      "isValid", "status", "frameStart", "frameEnd"))
    assert(request.originalBits.getWidth == 32)
    assert(request.kind.getWidth == 4)
    assert(request.operandBits.length == 6)
    assert(request.operandBits.forall(_.getWidth == 32))
    assert(result.predictedBits.getWidth == 32)
    assert(result.arithmeticExceptionFlags.getWidth == 5)
    assert(result.status.getWidth == 4)
    assert(HpezBinary32InterpolationPredictorContracts.requestPayload.fields
      .count(_.format == ScalarFormat.binary32) == 7)
  }

  it should "publish one valid family-native prediction service" in {
    val contract = HpezBinary32InterpolationPredictorContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.contractRevision == SchemaRevision(1, 0))
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("hpez"))
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.maxOutputPerInput.contains(1))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)
  }

  it should "bind HPEZ formula selection to the generic arithmetic service" in {
    val contract = HpezBinary32InterpolationPredictorContracts.service
    assert(contract.elaborationParameters.exists(binding =>
      binding.name == "arithmetic-service" &&
        binding.value == Binary32RationalLinearCombinationContracts.identity.value))
    val text = contract.ports.map(_.description).mkString(" ").toLowerCase
    Vector(
      "natural/not-a-knot", "adjacent cubic", "canonical +0",
      "left-to-right", "without contraction"
    ).foreach(phrase => assert(text.contains(phrase), phrase + ": " + text))
    assert(contract.numericOperationPolicy.get.inputDomains.size == 7)
  }
}
