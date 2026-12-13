/*
 * ReMoZ | manifest | HpezFp32PredictiveFrontEnd16x16NativeContractsSpec
 *
 * - Match every physical configuration and result field.
 * - Publish only the certified pre-entropy HPEZ boundary.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.families.hpez.{
  HpezFp32EncodedSample16x16,
  HpezFp32FrontEndConfig16x16
}
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the complete HPEZ Q2 front end to its public boundary and graph. */
class HpezFp32PredictiveFrontEnd16x16NativeContractsSpec
    extends AnyFlatSpec {
  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph =
    result.fold(issues => fail(issues.mkString(", ")), identity)

  behavior of "HPEZ Q2 FP32 16x16 predictive front-end contract"

  it should "match every physical configuration and result field" in {
    val config = new HpezFp32FrontEndConfig16x16
    val result = new HpezFp32EncodedSample16x16
    assert(config.elements.keySet == Set("frameId", "levelErrorBoundBits"))
    assert(config.frameId.getWidth == 16)
    assert(config.levelErrorBoundBits.length == 4)
    assert(config.levelErrorBoundBits.forall(_.getWidth == 64))
    assert(result.elements.keySet == Set(
      "frameId", "ordinal", "address", "level", "quantIndex",
      "reconstructedBits", "unpredictable", "unpredictableBits",
      "arithmeticExceptionFlags", "isValid", "status", "frameStart",
      "frameEnd"))
    assert(result.ordinal.getWidth == 8)
    assert(result.address.getWidth == 8)
    assert(result.reconstructedBits.getWidth == 32)

    val configFields =
      HpezFp32PredictiveFrontEnd16x16Contracts.configPayload.fields
    assert(configFields.head.format == ScalarFormat.UInt(16))
    assert(configFields.tail.map(_.format).forall(_ == ScalarFormat.binary64))
    assert(configFields.tail.map(_.name) == Vector(
      "level_1_error_bound_bits", "level_2_error_bound_bits",
      "level_3_error_bound_bits", "level_4_error_bound_bits"))
  }

  it should "publish only the certified pre-entropy HPEZ boundary" in {
    val contract = HpezFp32PredictiveFrontEnd16x16Contracts.service
    assert(contract.ports.map(_.name) ==
      Vector("config", "in", "out", "error"))
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("hpez"))
    assert(contract.correctness.isInstanceOf[
      CorrectnessClass.AbsoluteErrorBound])
    assert(contract.maxOutputPerInput.contains(256))
    assert(contract.inverse.contains(
      HpezFp32PredictiveReconstructor16x16Contracts.identity))
    assert(contract.elaborationParameters.exists(binding =>
      binding.name == "output-boundary" &&
        binding.value == "address-qualified-pre-entropy-records"))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "publish one service node and a fully native five-node implementation" in {
    val service = requireGraph(
      HpezFp32PredictiveFrontEnd16x16InstanceGraphs.service)
    assert(service.identity ==
      HpezFp32PredictiveFrontEnd16x16InstanceGraphs.serviceIdentity)
    assert(service.nodeCount == 1)
    assert(service.edgeCount == 0)
    assert(service.isFullyNative)

    val implementation = requireGraph(
      HpezFp32PredictiveFrontEnd16x16InstanceGraphs.implementation)
    assert(implementation.identity ==
      HpezFp32PredictiveFrontEnd16x16InstanceGraphs.implementationIdentity)
    assert(implementation.nodeCount == 5)
    assert(implementation.edgeCount == 3)
    assert(implementation.nativeNodeCount == 5)
    assert(implementation.isFullyNative)
    assert(implementation.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName).sorted == Vector(
      "gatherer.read_request->scratchpad.read_request",
      "predictor.out->quantizer.in",
      "scratchpad.read_response->gatherer.read_response"))
  }

  it should "register the family boundary with its five implementation contracts" in {
    val implementation = requireGraph(
      HpezFp32PredictiveFrontEnd16x16InstanceGraphs.implementation)
    val contracts = Vector(
      HpezFp32PredictiveFrontEnd16x16Contracts.service,
      HpezFp32PredictiveReconstructor16x16Contracts.service,
      HpezBinary32LinearReconstructorContracts.service) ++
      implementation.registry.identities.flatMap(identity =>
        implementation.registry.entry(identity).map(_.contract))
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }
}
