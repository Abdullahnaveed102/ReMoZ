/*
 * ReMoZ | manifest | Sz3Binary32InterpolationPredictorNativeContractsSpec
 *
 * - Match every physical request and result field.
 * - Publish one valid family-specific schema-1.7 service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.families.sz3.{
  Sz3Binary32PredictionRequest,
  Sz3Binary32PredictionResult
}
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class Sz3Binary32InterpolationPredictorNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "SZ3 binary32 interpolation predictor native contract"

  it should "match every physical request and result field" in {
    val request = new Sz3Binary32PredictionRequest
    val result = new Sz3Binary32PredictionResult
    assert(request.elements.keySet == Set(
      "originalBits", "firstBits", "secondBits", "kind",
      "frameStart", "frameEnd"
    ))
    assert(result.elements.keySet == Set(
      "originalBits", "predictedBits", "arithmeticExceptionFlags",
      "isValid", "status", "frameStart", "frameEnd"
    ))
    assert(request.originalBits.getWidth == 32)
    assert(request.firstBits.getWidth == 32)
    assert(request.secondBits.getWidth == 32)
    assert(request.kind.getWidth == 2)
    assert(result.predictedBits.getWidth == 32)
    assert(result.arithmeticExceptionFlags.getWidth == 5)
    assert(result.status.getWidth == 4)
    assert(Sz3Binary32InterpolationPredictorContracts.requestPayload.fields
      .map(_.format).take(3) == Vector.fill(3)(ScalarFormat.binary32))
    assert(Sz3Binary32InterpolationPredictorContracts.resultPayload.fields(1)
      .format == ScalarFormat.binary32)
  }

  it should "publish one valid family-specific schema-1.7 service" in {
    val contract = Sz3Binary32InterpolationPredictorContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.contractRevision == SchemaRevision(1, 0))
    assert(contract.category == ModuleCategory.PredictionStatistics)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.reuseScope == ReuseScope.FamilyCore("sz3"))
    assert(contract.inputs.map(_.name) == Vector("in"))
    assert(contract.outputs.map(_.name) == Vector("out"))
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.inverse.isEmpty)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)
  }

  it should "lock per-operation binary32 rounding and the non-codec boundary" in {
    val contract = Sz3Binary32InterpolationPredictorContracts.service
    val policy = contract.numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.nan == NaNPolicy.IeeePropagate)
    assert(policy.infinity == InfinityPolicy.IeeePropagate)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.signedZero == SignedZeroPolicy.PreserveDistinct)
    assert(policy.overflow == OverflowPolicy.ToInfinity)
    assert(policy.errorGuarantee == ErrorGuarantee.CorrectlyRounded)
    assert(policy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "predicted_bits")))
    val text = contract.ports.map(_.description).mkString(" ").toLowerCase
    Vector(
      "round", "without contraction", "protocolviolation",
      "child arithmetic flags", "downstream quantizer", "unpredictable"
    ).foreach(phrase => assert(text.contains(phrase), phrase + ": " + text))
    assert(!text.contains("compression ratio"))
    assert(!text.contains("complete compressor"))
  }
}
