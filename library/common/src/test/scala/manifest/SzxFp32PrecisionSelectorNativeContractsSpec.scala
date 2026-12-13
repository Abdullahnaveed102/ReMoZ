/*
 * ReMoZ | manifest | SzxFp32PrecisionSelectorNativeContractsSpec
 *
 * - Publish the exact frame configuration and compact block records.
 * - Lock finite domains and the upstream comparison semantics.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the upstream-selected SZx FP32 precision boundary and graph edge. */
class SzxFp32PrecisionSelectorNativeContractsSpec extends AnyFlatSpec {
  behavior of "native SZx FP32 precision-selector contract"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail("missing " + name))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail("missing " + name))

  it should "publish the exact frame configuration and compact block records" in {
    val contract = SzxFp32PrecisionSelectorContracts.service(128)
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.BlockTransform)
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.reuseScope == ReuseScope.FamilyCore("szx"))
    assert(input(contract, "cfg").payload ==
      SzxFp32PrecisionSelectorContracts.configPayload)
    assert(input(contract, "in").payload ==
      SzxFp32StatisticsContracts.medianPayload(128))
    assert(output(contract, "out").payload ==
      SzxFp32PrecisionSelectorContracts.resultPayload(128))
    assert(output(contract, "cfg_error").semantics.transfer ==
      TransferProtocol.ValidPulse)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
  }

  it should "lock finite domains and the upstream comparison semantics" in {
    val policy =
      SzxFp32PrecisionSelectorContracts.service(128)
        .numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.Exact)
    assert(policy.nan == NaNPolicy.Reject)
    assert(policy.infinity == InfinityPolicy.Reject)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.signedZero == SignedZeroPolicy.PreserveDistinct)
    assert(policy.overflow == OverflowPolicy.NotApplicable)
    assert(policy.comparison == ComparisonPolicy.StoredBitOrder)
    assert(policy.errorGuarantee == ErrorGuarantee.ExactValue)
    val domains = policy.inputDomains.map(item =>
      (item.field.portName, item.field.fieldName, item.domain)).toSet
    assert(domains.contains(
      ("cfg", "error_bound_bits",
        NumericInputDomain.PositiveFiniteNonzero)))
    assert(domains.contains(
      ("in", "radius_bits", NumericInputDomain.NonnegativeFinite)))
    assert(policy.rejectEnforcement.exists(
      _.statusOutput.contains("cfg_error")))
  }

  it should "extend the fully native direct graph without hiding an adapter" in {
    val graph = SzxFp32StatisticsInstanceGraphs.spineWithPrecision(128)
      .fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 5)
    assert(graph.edgeCount == 4)
    assert(graph.isFullyNative)
    val last = graph.edges.last
    assert(last.producer.instanceKey == "median")
    assert(last.outputName == "out")
    assert(last.consumer.instanceKey == "precision")
    assert(last.inputName == "in")
  }

  it should "reject an invalid capacity" in {
    assertThrows[IllegalArgumentException] {
      SzxFp32PrecisionSelectorContracts.service(0)
    }
    assertThrows[IllegalArgumentException] {
      SzxFp32PrecisionSelectorContracts.resultPayload(0)
    }
    assertThrows[IllegalArgumentException] {
      SzxFp32StatisticsInstanceGraphs.spineWithPrecision(0)
    }
  }
}
