/*
 * ReMoZ | manifest | SzxFp32ResidualNativeContractsSpec
 *
 * - Make opaque-to-numeric interpretation an explicit generic node.
 * - Publish correctly rounded delta and exact SZx symbol semantics.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Conformance and direct-edge checks for the genuine SZx residual path. */
class SzxFp32ResidualNativeContractsSpec extends AnyFlatSpec {
  behavior of "native SZx FP32 residual contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail("missing " + name))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail("missing " + name))

  it should "make opaque-to-numeric interpretation an explicit generic node" in {
    val adapter = RawBlockBinary32NumericViewContracts.adapter(128)
    assert(adapter.category == ModuleCategory.InterfaceAdapter)
    assert(adapter.reuseScope == ReuseScope.GenericPrimitive)
    assert(adapter.correctness == CorrectnessClass.Exact)
    assert(adapter.numericOperationPolicy.isEmpty)
    assert(input(adapter, "in").payload ==
      RawBlockArtifactStoreContracts.readResponse(
        ScalarFormat.binary32, 128))
    assert(output(adapter, "out").payload ==
      RawBlockBinary32NumericViewContracts.numericResponse(128))
    assert(CategoryContractPolicy.validate(adapter).isEmpty,
      CategoryContractPolicy.validate(adapter).mkString("; "))
  }

  it should "publish correctly rounded delta and exact SZx symbol semantics" in {
    val residual = SzxFp32ResidualEncoderContracts.service(128)
    assert(residual.category == ModuleCategory.QuantizationTransform)
    assert(residual.stateScope == StateScope.Block)
    assert(residual.stallBehavior == StallBehavior.InternallyReserved)
    assert(residual.correctness == CorrectnessClass.Exact)
    assert(residual.reuseScope == ReuseScope.FamilyCore("szx"))
    assert(input(residual, "in").payload ==
      RawBlockBinary32NumericViewContracts.numericResponse(128))
    assert(output(residual, "out").payload ==
      SzxFp32ResidualEncoderContracts.resultPayload(128))

    val policy = residual.numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.nan == NaNPolicy.Reject)
    assert(policy.infinity == InfinityPolicy.Reject)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.overflow == OverflowPolicy.Reject)
    assert(policy.errorGuarantee == ErrorGuarantee.CorrectlyRounded)
    assert(policy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "delta_bits")))
    assert(CategoryContractPolicy.validate(residual).isEmpty,
      CategoryContractPolicy.validate(residual).mkString("; "))
  }


  it should "publish a reciprocal reconstruction boundary" in {
    val encoder = SzxFp32ResidualEncoderContracts.service(128)
    val decoder = SzxFp32ResidualDecoderContracts.service(128)
    assert(encoder.inverse.contains(
      SzxFp32ResidualDecoderContracts.identity))
    assert(decoder.inverse.contains(
      SzxFp32ResidualEncoderContracts.identity))
    assert(decoder.category == ModuleCategory.QuantizationTransform)
    assert(decoder.stateScope == StateScope.Block)
    assert(decoder.stallBehavior == StallBehavior.InternallyReserved)
    assert(decoder.correctness == CorrectnessClass.Exact)
    assert(decoder.reuseScope == ReuseScope.FamilyCore("szx"))
    assert(input(decoder, "cfg").payload ==
      SzxFp32ResidualEncoderContracts.configPayload(128))
    assert(input(decoder, "in").payload ==
      SzxFp32ResidualDecoderContracts.fragmentPayload(128))
    assert(output(decoder, "out").payload ==
      SzxFp32ResidualDecoderContracts.resultPayload(128))

    val policy = decoder.numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.nan == NaNPolicy.Reject)
    assert(policy.infinity == InfinityPolicy.Reject)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.overflow == OverflowPolicy.Reject)
    assert(policy.errorGuarantee == ErrorGuarantee.CorrectlyRounded)
    assert(policy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "stored_bits")))
    assert(CategoryContractPolicy.validate(decoder).isEmpty,
      CategoryContractPolicy.validate(decoder).mkString("; "))
  }

  it should "connect store view and residual as a fully native path" in {
    val graph = SzxFp32ResidualInstanceGraphs.path(128)
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 3)
    assert(graph.edgeCount == 2)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      (edge.producer.instanceKey, edge.outputName,
        edge.consumer.instanceKey, edge.inputName)) == Vector(
      ("raw-store", "read_out", "numeric-view", "in"),
      ("numeric-view", "out", "residual", "in")
    ))
  }

  it should "reject unsupported capacities in every public constructor" in {
    Vector(0, 4097).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        RawBlockBinary32NumericViewContracts.adapter(capacity)
      }
      assertThrows[IllegalArgumentException] {
        SzxFp32ResidualEncoderContracts.service(capacity)
      }
      assertThrows[IllegalArgumentException] {
        SzxFp32ResidualDecoderContracts.service(capacity)
      }
      assertThrows[IllegalArgumentException] {
        SzxFp32ResidualInstanceGraphs.path(capacity)
      }
    }
  }
}
