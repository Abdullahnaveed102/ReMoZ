/*
 * ReMoZ | manifest | HpezFp32QuantizedArtifactStore16x16NativeContractsSpec
 *
 * - Publish a strict family boundary into the generic dense/side type.
 * - Expose the exact generic addressed-store descriptor and read ports.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the retained HPEZ Q2 artifacts to direct native library boundaries. */
class HpezFp32QuantizedArtifactStore16x16NativeContractsSpec
    extends AnyFlatSpec {
  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name"))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name"))

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity)

  private val store = DenseSideFrameStorageContracts.frameStoreAddressed(
    denseBits = 16,
    sideBits = 32,
    maxDenseItems = 256,
    maxSideItems = 256,
    frameIdBits = 16,
    metadataBits = 256,
    sideSentinel = Some(0),
    useExplicitBlockRam = true)

  behavior of "HPEZ Q2 FP32 retained-artifact native contracts"

  it should "publish a strict family boundary into the generic dense/side type" in {
    val front = HpezFp32PredictiveFrontEnd16x16Contracts.service
    val adapter = HpezFp32QuantizedArtifactStore16x16Contracts.adapter
    val splitter = DenseSideContracts.splitter(16, 32)

    assert(adapter.category == ModuleCategory.InterfaceAdapter)
    assert(adapter.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(adapter.correctness == CorrectnessClass.Structural)
    assert(adapter.reuseScope == ReuseScope.FormatBoundary("hpez"))
    assert(adapter.maxOutputPerInput.contains(1))
    assert(TypeCompatibility.payload(
      output(front, "out").payload,
      input(adapter, "in").payload) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      output(adapter, "out").payload,
      input(splitter, "in").payload) == TypeCompatibility.Direct)
    assert(output(adapter, "out").payload ==
      DenseSideContracts.atomPayload(16, 32))
    assert(CategoryContractPolicy.validate(adapter).isEmpty,
      CategoryContractPolicy.validate(adapter).mkString("; "))
  }

  it should "expose the exact generic addressed-store descriptor and read ports" in {
    val service = HpezFp32QuantizedArtifactStore16x16Contracts.service
    assert(service.category == ModuleCategory.StorageBuffering)
    assert(service.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(service.reuseScope == ReuseScope.FamilyCore("hpez"))
    assert(service.correctness ==
      HpezFp32PredictiveFrontEnd16x16Contracts.service.correctness)
    val frontPolicy =
      HpezFp32PredictiveFrontEnd16x16Contracts.service.numericOperationPolicy.get
    val servicePolicy = service.numericOperationPolicy.get
    assert(servicePolicy.copy(rejectEnforcement = frontPolicy.rejectEnforcement) ==
      frontPolicy)
    assert(servicePolicy.rejectEnforcement.contains(
      RejectEnforcement(statusOutput = Some("error"))))
    assert(service.ports.map(_.name) == Vector(
      "config", "in", "descriptor", "dense_read", "dense_out",
      "side_read", "side_out", "release", "error", "busy"))

    Vector("descriptor", "dense_out", "side_out").foreach { name =>
      assert(output(service, name).payload == output(store, name).payload)
    }
    Vector("dense_read", "side_read", "release").foreach { name =>
      assert(input(service, name).payload == input(store, name).payload)
    }
    assert(service.elaborationParameters.exists(binding =>
      binding.name == "storage" && binding.value == "explicit-block-ram"))
    assert(CategoryContractPolicy.validate(service).isEmpty,
      CategoryContractPolicy.validate(service).mkString("; "))
  }

  it should "form a fully native four-node retained-artifact graph" in {
    val graph = requireGraph(
      HpezFp32QuantizedArtifactStore16x16InstanceGraphs.implementation)
    assert(graph.identity ==
      HpezFp32QuantizedArtifactStore16x16InstanceGraphs.implementationIdentity)
    assert(graph.nodeCount == 4)
    assert(graph.edgeCount == 4)
    assert(graph.nativeNodeCount == 4)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}").sorted == Vector(
      "dense-side-splitter.dense->addressed-store.dense_in",
      "dense-side-splitter.side->addressed-store.side_in",
      "family-adapter.out->dense-side-splitter.in",
      "predictive-front-end.out->family-adapter.in"))

    val contracts = Vector(
      HpezFp32QuantizedArtifactStore16x16Contracts.service,
      HpezFp32PredictiveReconstructor16x16Contracts.service,
      DenseSideContracts.joiner(16, 32)) ++
      graph.registry.identities.flatMap(identity =>
        graph.registry.entry(identity).map(_.contract))
    val registry = ModuleRegistry.build(contracts.map(RegistryEntry(_)))
    assert(registry.isRight, registry.left.toOption.getOrElse(Vector.empty)
      .mkString("; "))
  }
}
