/*
 * ReMoZ | manifest | Sz3Binary32TraversalNativeContractsSpec
 *
 * - Match the public configuration and scalar stream formats.
 * - Publish valid reciprocal family-pipeline contracts.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.Sz3Binary32TraversalCodecConfig
import org.scalatest.flatspec.AnyFlatSpec

class Sz3Binary32TraversalNativeContractsSpec extends AnyFlatSpec {
  behavior of "typed SZ3 binary32 traversal contracts"

  it should "match the public configuration and scalar stream formats" in {
    val config = new Sz3Binary32TraversalCodecConfig(64)
    assert(config.elements.keySet ==
      Set("frameId", "sampleCount", "errorBoundBits"))
    assert(config.frameId.getWidth == 16)
    assert(config.sampleCount.getWidth == 7)
    assert(config.errorBoundBits.getWidth == 32)
    assert(Sz3Binary32TraversalContracts.config(64).fields.last.format ==
      ScalarFormat.binary32)
    assert(Sz3Binary32TraversalContracts.sample.format ==
      ScalarFormat.binary32)
    assert(Sz3Binary32TraversalContracts.sample.envelope ==
      ScalarEnvelope.FramedSampleBeat)
  }

  it should "publish valid reciprocal family-pipeline contracts" in {
    val forward = Sz3Binary32TraversalContracts.compressor(64)
    val inverse = Sz3Binary32TraversalContracts.decompressor(64)
    Vector(forward, inverse).foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.category == ModuleCategory.QuantizationTransform)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness.isInstanceOf[
        CorrectnessClass.AbsoluteErrorBound])
      assert(contract.reuseScope == ReuseScope.PipelineRecipe("sz3"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString(", "))
    }
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(ModuleRegistry.build(Vector(
      RegistryEntry(forward), RegistryEntry(inverse))).isRight)
  }

  it should "lock typed E raw-special handling and the direct data graph" in {
    val forward = Sz3Binary32TraversalContracts.compressor(64)
    val policy = forward.numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.errorGuarantee == ErrorGuarantee.Absolute)
    assert(policy.errorBoundSource.contains(
      ErrorBoundSource.ConfigurationField(
        Sz3Binary32TraversalContracts.configSchema,
        "error_bound_bits"
      )
    ))
    assert(policy.inputDomains == Vector(ScopedNumericInputDomain(
      NumericFieldReference("cfg", "error_bound_bits"),
      NumericInputDomain.PositiveFiniteNonzero
    )))
    val graph = Sz3Binary32TraversalInstanceGraphs.roundTrip(64)
    assert(graph.isRight, graph.left.toOption.getOrElse(Vector.empty).mkString(", "))
    val built = graph.toOption.get
    assert(built.nodeCount == 2)
    assert(built.edgeCount == 2)
    assert(built.isFullyNative)
    assert(built.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName
    ) == Vector(
      "compressor.index->decompressor.index",
      "compressor.unpredictable->decompressor.unpredictable"
    ))
    val text = forward.ports.map(_.description).mkString(" ").toLowerCase
    Vector("binary32", "nonfinite", "raw escape", "interpolation visit order")
      .foreach(phrase => assert(text.contains(phrase), phrase + ": " + text))
  }

  it should "reject capacities outside the bounded profile" in {
    Vector(0, 1, 4097).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Sz3Binary32TraversalContracts.compressor(capacity)
      }
      assertThrows[IllegalArgumentException] {
        Sz3Binary32TraversalContracts.decompressor(capacity)
      }
    }
  }
}
