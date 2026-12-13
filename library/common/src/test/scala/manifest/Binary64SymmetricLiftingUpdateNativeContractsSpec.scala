/*
 * ReMoZ | manifest | Binary64SymmetricLiftingUpdateNativeContractsSpec
 *
 * - Publish one policy-valid generic transform service.
 * - Make all operands, operation order, and exceptions explicit.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the reusable lifting update's schema and ordered arithmetic meaning. */
class Binary64SymmetricLiftingUpdateNativeContractsSpec extends AnyFlatSpec {
  behavior of "Binary64SymmetricLiftingUpdate native contract"

  it should "publish one policy-valid generic transform service" in {
    val contract = Binary64SymmetricLiftingUpdateContracts.service
    assert(CategoryContractPolicy.validate(contract).isEmpty)
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.inverse.isEmpty)
  }

  it should "make all operands, operation order, and exceptions explicit" in {
    val contract = Binary64SymmetricLiftingUpdateContracts.service
    assert(contract.ports.map(_.payload) == Vector(
      Binary64SymmetricLiftingUpdateContracts.request,
      Binary64SymmetricLiftingUpdateContracts.result))
    val request = Binary64SymmetricLiftingUpdateContracts.request
    assert(request.fields.map(_.name) == Vector(
      "center_bits", "left_bits", "right_bits", "coefficient_bits",
      "subtract_product"))
    assert(request.fields.take(4).forall(_.format == ScalarFormat.binary64))
    assert(contract.elaborationParameters.exists(
      _.value == "sum-neighbors-then-multiply-then-update-center"))
    val numeric = contract.numericOperationPolicy.get
    assert(numeric.intermediateFormat == ScalarFormat.binary64)
    assert(numeric.rounding == RoundingMode.NearestTiesEven)
    assert(numeric.errorGuarantee == ErrorGuarantee.CorrectlyRounded)
    assert(numeric.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "stored_bits")))
  }
}
