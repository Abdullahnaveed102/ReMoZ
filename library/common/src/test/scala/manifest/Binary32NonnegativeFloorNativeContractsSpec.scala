/*
 * ReMoZ | manifest | Binary32NonnegativeFloorNativeContractsSpec
 *
 * - Match the physical parameterized result and pass policy validation.
 * - State the accepted domain, rejection path, and floor semantics.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import modularhwcomp.quantization.Binary32NonnegativeFloorResult
import org.scalatest.flatspec.AnyFlatSpec

class Binary32NonnegativeFloorNativeContractsSpec extends AnyFlatSpec {
  behavior of "Binary32NonnegativeFloor native contract"

  it should "match the physical parameterized result and pass policy validation" in {
    val contract = Binary32NonnegativeFloorContracts.service(17)
    val rtlResult = new Binary32NonnegativeFloorResult(17)
    assert(rtlResult.elements.keySet == Set("value", "isValid", "inexact"))
    assert(rtlResult.value.getWidth == 17)
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.inputs.head.payload == Binary32NonnegativeFloorContracts.requestPayload)
    assert(contract.outputs.head.payload ==
      Binary32NonnegativeFloorContracts.resultPayload(17))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
  }

  it should "state the accepted domain, rejection path, and floor semantics" in {
    val contract = Binary32NonnegativeFloorContracts.service(17)
    val policy = contract.numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.TowardZero)
    assert(policy.nan == NaNPolicy.Reject)
    assert(policy.infinity == InfinityPolicy.Reject)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.signedZero == SignedZeroPolicy.NumericEqualCanonicalPositive)
    assert(policy.overflow == OverflowPolicy.Reject)
    assert(policy.errorGuarantee == ErrorGuarantee.CorrectlyRounded)
    assert(policy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "value")))
    assert(policy.rejectEnforcement.contains(RejectEnforcement(fallback = Some(
      RejectFallback("out", "modularhwcomp.fallback.canonical-zero-invalid-result")
    ))))
    assert(policy.inputDomains == Vector(ScopedNumericInputDomain(
      NumericFieldReference("in", "value"),
      NumericInputDomain.NonnegativeFinite
    )))
    assert(contract.outputs.head.description.contains("is_valid=false"))
  }

  it should "keep width in instance identity and make no codec claim" in {
    val seventeen = Binary32NonnegativeFloorContracts.service(17)
    val thirtyTwo = Binary32NonnegativeFloorContracts.service(32)
    assert(seventeen.identity == thirtyTwo.identity)
    assert(seventeen.elaborationParameters.map(_.value) == Vector("17"))
    assert(thirtyTwo.elaborationParameters.map(_.value) == Vector("32"))
    assert(seventeen.inverse.isEmpty)
    assert(seventeen.maxOutputPerInput.contains(1))
    assert(!seventeen.outputs.head.description.contains("compression ratio"))
  }
}
