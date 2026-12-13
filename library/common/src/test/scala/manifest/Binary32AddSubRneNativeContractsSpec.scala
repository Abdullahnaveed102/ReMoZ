/*
 * ReMoZ | manifest | Binary32AddSubRneNativeContractsSpec
 *
 * - Publish one correctly-rounded schema-1.7 arithmetic service.
 * - Keep arithmetic distinct from transport and codec guarantees.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class Binary32AddSubRneNativeContractsSpec extends AnyFlatSpec {
  behavior of "Binary32AddSubRne native contract"

  it should "publish one correctly-rounded schema-1.7 arithmetic service" in {
    val contract = Binary32AddSubRneContracts.service
    assert(contract.identity ==
      ModuleIdentity.requireValid(
        "modularhwcomp.generic.quantization.binary32-add-sub-rne"))
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.contractRevision == SchemaRevision(1, 1))
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.ports.map(_.name) == Vector("in", "out"))
    assert(contract.ports.head.payload ==
      Binary32AddSubRneContracts.requestPayload)
    assert(contract.ports.last.payload ==
      Binary32AddSubRneContracts.resultPayload)

    val policy = contract.numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.nan == NaNPolicy.CanonicalizeQuiet)
    assert(policy.infinity == InfinityPolicy.IeeePropagate)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.overflow == OverflowPolicy.ToInfinity)
    assert(policy.intermediateFormat == ScalarFormat.binary32)
    assert(policy.errorGuarantee == ErrorGuarantee.CorrectlyRounded)
    assert(policy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "stored_bits")))
    assert(contract.inverse.isEmpty)
  }

  it should "keep arithmetic distinct from transport and codec guarantees" in {
    val contract = Binary32AddSubRneContracts.service
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    val description = contract.ports.last.description
    assert(description.contains("correctly rounded"))
    assert(description.contains("exception_flags"))
    assert(!description.contains("compression ratio"))
  }

  it should "publish the same semantics with an explicit iterative architecture" in {
    val baseline = Binary32AddSubRneContracts.service
    val iterative = Binary32AddSubRneIterativeContracts.service
    assert(iterative.identity == baseline.identity)
    assert(iterative.contractRevision == SchemaRevision(1, 2))
    assert(iterative.category == baseline.category)
    assert(iterative.interfaceProfile == baseline.interfaceProfile)
    assert(iterative.ports.map(port => (port.name, port.payload)) ==
      baseline.ports.map(port => (port.name, port.payload)))
    assert(iterative.numericOperationPolicy ==
      baseline.numericOperationPolicy)
    assert(iterative.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap == Map(
        "architecture" -> "portable-multicycle-iterative",
        "worst-case-initiation-interval-cycles" -> "8"
      ))
    val description = iterative.ports.find(_.name == "out").get.description
    assert(description.contains("worst-case initiation interval of eight"))
    assert(description.contains("no same-edge turnover"))
  }
}
