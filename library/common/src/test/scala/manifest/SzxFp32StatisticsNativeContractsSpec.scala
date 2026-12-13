/*
 * ReMoZ | manifest | SzxFp32StatisticsNativeContractsSpec
 *
 * - Publish capacity-specific compact radius and median records.
 * - Lock staged binary32 arithmetic and canonical rejection.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the direct native boundary of the genuine SZx FP32 statistics spine. */
class SzxFp32StatisticsNativeContractsSpec extends AnyFlatSpec {
  behavior of "native SZx FP32 statistics contracts"

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input"))
  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output"))

  it should "publish capacity-specific compact radius and median records" in {
    val radius = SzxFp32StatisticsContracts.radius(128)
    val median = SzxFp32StatisticsContracts.median(128)

    assert(radius.category == ModuleCategory.PredictionStatistics)
    assert(radius.interfaceProfile == InterfaceProfile.BlockTransform)
    assert(radius.stateScope == StateScope.Block)
    assert(radius.reuseScope == ReuseScope.FamilyCore("szx"))
    assert(input(radius).payload ==
      FloatingBlockStatisticsContracts.minMaxSummary(
        ScalarFormat.binary32, 128))
    assert(output(radius).payload ==
      SzxFp32StatisticsContracts.radiusPayload(128))
    assert(input(median).payload == output(radius).payload)
    assert(output(median).payload ==
      SzxFp32StatisticsContracts.medianPayload(128))
    assert(TypeCompatibility.ports(output(radius), input(median)) ==
      TypeCompatibility.Direct)

    Vector(radius, median).foreach { contract =>
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.inverse.isEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
  }

  it should "lock staged binary32 arithmetic and canonical rejection" in {
    val radiusPolicy =
      SzxFp32StatisticsContracts.radius(128).numericOperationPolicy.get
    val medianPolicy =
      SzxFp32StatisticsContracts.median(128).numericOperationPolicy.get

    Vector(radiusPolicy, medianPolicy).foreach { policy =>
      assert(policy.rounding == RoundingMode.NearestTiesEven)
      assert(policy.nan == NaNPolicy.Reject)
      assert(policy.infinity == InfinityPolicy.Reject)
      assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
      assert(policy.signedZero == SignedZeroPolicy.PreserveDistinct)
      assert(policy.overflow == OverflowPolicy.Reject)
      assert(policy.intermediateFormat == ScalarFormat.binary32)
      assert(policy.errorGuarantee == ErrorGuarantee.CorrectlyRounded)
      assert(policy.rejectEnforcement.flatMap(_.fallback)
        .exists(_.behaviorIdentity ==
          "modularhwcomp.fallback.canonical-zero-invalid-result"))
    }
    assert(radiusPolicy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "radius_bits")))
    assert(medianPolicy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "median_bits")))
  }

  it should "expose a fully native four-node direct graph" in {
    val graph = SzxFp32StatisticsInstanceGraphs.spine(128)
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 4)
    assert(graph.edgeCount == 3)
    assert(graph.nativeNodeCount == 4)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      (edge.producer.instanceKey, edge.outputName,
        edge.consumer.instanceKey, edge.inputName)) == Vector(
      ("collector", "out", "min-max", "in"),
      ("min-max", "out", "radius", "in"),
      ("radius", "out", "median", "in")
    ))
  }

  it should "make capacity differences non-connectable" in {
    val radius128 = SzxFp32StatisticsContracts.radius(128)
    val median64 = SzxFp32StatisticsContracts.median(64)
    assert(TypeCompatibility.ports(output(radius128), input(median64))
      .isInstanceOf[TypeCompatibility.Incompatible])
    assertThrows[IllegalArgumentException] {
      SzxFp32StatisticsContracts.radius(0)
    }
    assertThrows[IllegalArgumentException] {
      SzxFp32StatisticsContracts.median(0)
    }
    assertThrows[IllegalArgumentException] {
      SzxFp32StatisticsInstanceGraphs.spine(0)
    }
  }
}
