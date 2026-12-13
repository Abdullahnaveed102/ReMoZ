/*
 * ReMoZ | manifest | HpezFp32PredictiveReconstructor16x16NativeContractsSpec
 *
 * - Match the physical configuration and reciprocal identities.
 * - Publish one service and seven fully native implementation nodes.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.families.hpez.HpezFp32ReconstructorConfig16x16
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the HPEZ reciprocal wrapper to its public boundary and native graph. */
class HpezFp32PredictiveReconstructor16x16NativeContractsSpec
    extends AnyFlatSpec {
  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph =
    result.fold(issues => fail(issues.mkString(", ")), identity)

  behavior of "HPEZ Q2 FP32 16x16 predictive reconstructor contract"

  it should "match the physical configuration and reciprocal identities" in {
    val config = new HpezFp32ReconstructorConfig16x16
    assert(config.elements.keySet == Set(
      "frameId", "levelErrorBoundBits", "unpredictableCount"))
    assert(config.frameId.getWidth == 16)
    assert(config.levelErrorBoundBits.length == 4)
    assert(config.levelErrorBoundBits.forall(_.getWidth == 64))
    assert(config.unpredictableCount.getWidth == 9)

    val contract = HpezFp32PredictiveReconstructor16x16Contracts.service
    assert(contract.ports.map(_.name) == Vector(
      "config", "indices", "unpredictable", "out", "error", "busy"))
    assert(contract.category == ModuleCategory.BitstreamEntropy)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("hpez"))
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.inverse.contains(
      HpezFp32PredictiveFrontEnd16x16Contracts.identity))
    assert(HpezFp32PredictiveFrontEnd16x16Contracts.service.inverse.contains(
      contract.identity))
    val output = contract.outputs.find(_.name == "out").get.payload
    assert(output == PayloadType.Scalar(
      ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "publish one service and seven fully native implementation nodes" in {
    val service = requireGraph(
      HpezFp32PredictiveReconstructor16x16InstanceGraphs.service)
    assert(service.nodeCount == 1)
    assert(service.edgeCount == 0)
    assert(service.isFullyNative)

    val implementation = requireGraph(
      HpezFp32PredictiveReconstructor16x16InstanceGraphs.implementation)
    assert(implementation.nodeCount == 7)
    assert(implementation.edgeCount == 3)
    assert(implementation.nativeNodeCount == 7)
    assert(implementation.isFullyNative)
    assert(implementation.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName).sorted == Vector(
      "gatherer.read_request->scratchpad.read_request",
      "scratchpad.read_response->gatherer.read_response",
      "sentinel-adapter.out->dense-side-joiner.dense"))
  }

  it should "build one registry containing both reciprocal services and every node" in {
    val implementation = requireGraph(
      HpezFp32PredictiveReconstructor16x16InstanceGraphs.implementation)
    val contracts = Vector(
      HpezFp32PredictiveFrontEnd16x16Contracts.service,
      HpezFp32PredictiveReconstructor16x16Contracts.service,
      HpezBinary32LinearQuantizerContracts.service,
      DenseSideContracts.splitter(16, 32)) ++
      implementation.registry.identities.flatMap(identity =>
        implementation.registry.entry(identity).map(_.contract))
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }
}
