/*
 * ReMoZ | manifest | SperrFp32TileConditionerNativeContractsSpec
 *
 * - Publish one strict family frame transform.
 * - Make the selected source, working format, and extent explicit.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the frame extent, numeric representation, and constant-tile rule. */
class SperrFp32TileConditionerNativeContractsSpec extends AnyFlatSpec {
  behavior of "SPERR FP32 tile conditioner native contract"

  it should "publish one strict family frame transform" in {
    val contract = SperrFp32TileConditionerContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.reuseScope == ReuseScope.FamilyCore("sperr"))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
    assert(ModuleRegistry.build(Vector(RegistryEntry(contract))).isRight)
  }

  it should "make the selected source, working format, and extent explicit" in {
    val contract = SperrFp32TileConditionerContracts.service
    assert(contract.ports.map(_.payload) == Vector(
      SperrFp32TileConditionerContracts.source,
      SperrFp32TileConditionerContracts.summary,
      SperrFp32TileConditionerContracts.conditioned,
      SperrFp32TileConditionerContracts.status))
    assert(SperrFp32TileConditionerContracts.source.format ==
      ScalarFormat.binary32)
    assert(SperrFp32TileConditionerContracts.conditioned.format ==
      ScalarFormat.binary64)
    assert(SperrFp32TileConditionerContracts.summary.fields.map(_.name) ==
      Vector("is_constant", "mean_or_constant_bits", "sample_count",
        "exception_flags"))
    assert(contract.elaborationParameters.exists(binding =>
      binding.name == "tile-width" && binding.value == "16"))
    assert(contract.elaborationParameters.exists(binding =>
      binding.name == "tile-height" && binding.value == "16"))
    assert(contract.inverse.isEmpty)
    val numeric = contract.numericOperationPolicy.get
    assert(numeric.rounding == RoundingMode.NearestTiesEven)
    assert(numeric.nan == NaNPolicy.Reject)
    assert(numeric.infinity == InfinityPolicy.Reject)
    assert(numeric.intermediateFormat == ScalarFormat.binary64)
    assert(numeric.correctlyRoundedDestination.contains(
      NumericFieldReference("summary", "mean_or_constant_bits")))
  }
}
