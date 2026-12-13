/*
 * ReMoZ | manifest | Binary32MulRneNativeContractsSpec
 *
 * - Publish one correctly-rounded schema-1.7 multiply service.
 * - Make no inverse or codec-level guarantee.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class Binary32MulRneNativeContractsSpec extends AnyFlatSpec {
  behavior of "Binary32MulRne native contract"

  it should "publish one correctly-rounded schema-1.7 multiply service" in {
    val contract = Binary32MulRneContracts.service
    assert(contract.identity == ModuleIdentity.requireValid(
      "modularhwcomp.generic.quantization.binary32-mul-rne"))
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.contractRevision == SchemaRevision(1, 3))
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.ports.map(_.name) == Vector("in", "out"))
    assert(contract.ports.head.payload == Binary32MulRneContracts.requestPayload)
    assert(contract.ports.last.payload == Binary32MulRneContracts.resultPayload)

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
  }

  it should "make no inverse or codec-level guarantee" in {
    val contract = Binary32MulRneContracts.service
    assert(contract.inverse.isEmpty)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(!contract.ports.last.description.contains("compression ratio"))
  }

  it should "publish the same semantics with an explicit iterative architecture" in {
    val baseline = Binary32MulRneContracts.service
    val iterative = Binary32MulRneIterativeContracts.service
    assert(iterative.identity == baseline.identity)
    assert(iterative.contractRevision == SchemaRevision(1, 4))
    assert(iterative.ports.map(port => (port.name, port.payload)) ==
      baseline.ports.map(port => (port.name, port.payload)))
    assert(iterative.numericOperationPolicy ==
      baseline.numericOperationPolicy)
    assert(iterative.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap == Map(
        "architecture" -> "portable-multicycle-iterative",
        "significand-product-iterations" -> "24",
        "worst-case-initiation-interval-cycles" -> "31"
      ))
    val description = iterative.ports.find(_.name == "out").get.description
    assert(description.contains("worst-case initiation interval of 31"))
    assert(description.contains("no same-edge turnover"))
  }
}
