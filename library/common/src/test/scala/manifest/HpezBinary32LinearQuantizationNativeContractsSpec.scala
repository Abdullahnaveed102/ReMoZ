/*
 * ReMoZ | manifest | HpezBinary32LinearQuantizationNativeContractsSpec
 *
 * - Match every physical configuration and output field.
 * - Publish a strict reference-profile bounded service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.families.hpez.{
  HpezBinary32QuantizedSample,
  HpezBinary32QuantizerConfig,
  HpezBinary32ReconstructedSample,
  HpezBinary32RecoverySample
}
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class HpezBinary32LinearQuantizationNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "HPEZ binary32 quantizer native contract"

  it should "match every physical configuration and output field" in {
    val config = new HpezBinary32QuantizerConfig
    val result = new HpezBinary32QuantizedSample
    assert(config.elements.keySet ==
      Set("frameId", "level", "errorBoundBits"))
    assert(config.frameId.getWidth == 16)
    assert(config.level.getWidth == 3)
    assert(config.errorBoundBits.getWidth == 64)
    assert(result.elements.keySet == Set(
      "quantIndex", "reconstructedBits", "unpredictable",
      "unpredictableBits", "arithmeticExceptionFlags", "isValid",
      "status", "frameStart", "frameEnd"))
    assert(result.quantIndex.getWidth == 16)
    assert(HpezBinary32LinearQuantizerContracts
      .configPayload.fields(2).format == ScalarFormat.binary64)
  }

  it should "publish a strict reference-profile bounded service" in {
    val contract = HpezBinary32LinearQuantizerContracts.service
    assert(contract.ports.map(_.name) ==
      Vector("cfg", "cfg_error", "in", "out"))
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("hpez"))
    assert(contract.correctness.isInstanceOf[
      CorrectnessClass.AbsoluteErrorBound])
    assert(contract.elaborationParameters.exists(binding =>
      binding.name == "algorithm" &&
        binding.value == "qoz-2.0.0.0-linear-quantizer"))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
  }

  behavior of "HPEZ binary32 reconstructor native contract"

  it should "match every physical recovery and output field" in {
    val recovery = new HpezBinary32RecoverySample
    val result = new HpezBinary32ReconstructedSample
    assert(recovery.elements.keySet == Set(
      "quantIndex", "predictedBits", "unpredictableBits",
      "arithmeticExceptionFlags", "isValid", "status", "frameStart",
      "frameEnd"))
    assert(result.elements.keySet == Set(
      "reconstructedBits", "arithmeticExceptionFlags", "isValid",
      "status", "frameStart", "frameEnd"))
    assert(HpezBinary32LinearReconstructorContracts
      .recoveryPayload.fields(1).format == ScalarFormat.binary32)
  }

  it should "form a valid reciprocal registry pair" in {
    val forward = HpezBinary32LinearQuantizerContracts.service
    val inverse = HpezBinary32LinearReconstructorContracts.service
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(CategoryContractPolicy.validate(inverse).isEmpty,
      CategoryContractPolicy.validate(inverse).mkString(", "))
    assert(ModuleRegistry.build(Vector(
      RegistryEntry(forward), RegistryEntry(inverse))).isRight)
  }
}
