/*
 * ReMoZ | manifest | Binary32DivRneNativeContractsSpec
 *
 * - Publish one correctly-rounded iterative schema-1.7 service.
 * - Declare reserved variable latency without a codec guarantee.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class Binary32DivRneNativeContractsSpec extends AnyFlatSpec {
  behavior of "Binary32DivRne native contract"

  it should "publish one correctly-rounded iterative schema-1.7 service" in {
    val contract = Binary32DivRneContracts.service
    assert(contract.identity == ModuleIdentity.requireValid(
      "modularhwcomp.generic.quantization.binary32-div-rne"))
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.contractRevision == SchemaRevision(1, 0))
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.ports.map(_.name) == Vector("in", "out"))
    assert(contract.ports.head.payload == Binary32DivRneContracts.requestPayload)
    assert(contract.ports.last.payload == Binary32DivRneContracts.resultPayload)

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

  it should "declare reserved variable latency without a codec guarantee" in {
    val contract = Binary32DivRneContracts.service
    assert(contract.inverse.isEmpty)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.ports.last.description.contains("operand-class dependent"))
    assert(!contract.ports.last.description.contains("compression ratio"))
  }
}
