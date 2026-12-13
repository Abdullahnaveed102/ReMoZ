/*
 * ReMoZ | manifest | Sz3Binary32LinearReconstructorNativeContractsSpec
 *
 * - Match the physical recovery and reconstructed records.
 * - Publish a valid frame-scoped exact-format inverse service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.families.sz3.{
  Sz3Binary32ReconstructedSample,
  Sz3Binary32RecoverySample
}
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class Sz3Binary32LinearReconstructorNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "SZ3 binary32 linear reconstructor native contract"

  it should "match the physical recovery and reconstructed records" in {
    val recovery = new Sz3Binary32RecoverySample
    val result = new Sz3Binary32ReconstructedSample
    assert(recovery.elements.keySet == Set(
      "quantIndex", "predictedBits", "unpredictableBits",
      "arithmeticExceptionFlags", "isValid", "status", "frameStart",
      "frameEnd"
    ))
    assert(recovery.quantIndex.getWidth == 16)
    assert(recovery.predictedBits.getWidth == 32)
    assert(recovery.unpredictableBits.getWidth == 32)
    assert(result.elements.keySet == Set(
      "reconstructedBits", "arithmeticExceptionFlags", "isValid", "status",
      "frameStart", "frameEnd"
    ))
    assert(result.reconstructedBits.getWidth == 32)
    assert(Sz3Binary32LinearReconstructorContracts
      .recoveryPayload.fields(1).format == ScalarFormat.binary32)
    assert(Sz3Binary32LinearReconstructorContracts
      .resultPayload.fields.head.format == ScalarFormat.binary32)
  }

  it should "publish a valid frame-scoped exact-format inverse service" in {
    val contract = Sz3Binary32LinearReconstructorContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.ports.map(_.name) ==
      Vector("cfg", "cfg_error", "in", "out", "error"))
    assert(contract.reuseScope == ReuseScope.FamilyCore("sz3"))
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
  }

  it should "lock exact raw escape semantics and the reciprocal pair" in {
    val inverse = Sz3Binary32LinearReconstructorContracts.service
    val forward = Sz3Binary32LinearQuantizerContracts.service
    val policy = inverse.numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.errorGuarantee == ErrorGuarantee.CorrectlyRounded)
    assert(policy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "reconstructed_bits")
    ))
    assert(policy.inputDomains == Vector(ScopedNumericInputDomain(
      NumericFieldReference("cfg", "error_bound_bits"),
      NumericInputDomain.PositiveFiniteNonzero
    )))
    assert(inverse.inverse.contains(forward.identity))
    assert(forward.inverse.contains(inverse.identity))
    assert(ModuleRegistry.build(Vector(
      RegistryEntry(forward), RegistryEntry(inverse))).isRight)
    val text = inverse.ports.map(_.description).mkString(" ").toLowerCase
    Vector(
      "prediction regenerated",
      "index zero",
      "every unpredictable stored bit exactly",
      "two-stage rne",
      "canonical-zero unpredictable_bits"
    ).foreach(phrase => assert(text.contains(phrase), phrase + ": " + text))
  }
}
