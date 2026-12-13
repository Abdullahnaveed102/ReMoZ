/*
 * ReMoZ | manifest | Sz3Binary32LinearQuantizerNativeContractsSpec
 *
 * - Match physical configuration and result records.
 * - Publish a valid frame-scoped bounded family service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.families.sz3.{
  Sz3Binary32QuantizedSample,
  Sz3Binary32QuantizerConfig
}
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class Sz3Binary32LinearQuantizerNativeContractsSpec extends AnyFlatSpec {
  behavior of "SZ3 binary32 linear quantizer native contract"

  it should "match physical configuration and result records" in {
    val config = new Sz3Binary32QuantizerConfig
    val result = new Sz3Binary32QuantizedSample
    assert(config.elements.keySet == Set("frameId", "errorBoundBits"))
    assert(config.frameId.getWidth == 16)
    assert(config.errorBoundBits.getWidth == 32)
    assert(result.elements.keySet == Set(
      "quantIndex", "reconstructedBits", "unpredictable",
      "unpredictableBits", "arithmeticExceptionFlags", "isValid",
      "status", "frameStart", "frameEnd"
    ))
    assert(result.quantIndex.getWidth == 16)
    assert(result.reconstructedBits.getWidth == 32)
    assert(result.unpredictableBits.getWidth == 32)
    assert(Sz3Binary32LinearQuantizerContracts.configPayload.fields(1).format ==
      ScalarFormat.binary32)
    assert(Sz3Binary32LinearQuantizerContracts.resultPayload.fields(1).format ==
      ScalarFormat.binary32)
  }

  it should "publish a valid frame-scoped bounded family service" in {
    val contract = Sz3Binary32LinearQuantizerContracts.service
    assert(contract.schema == ContractSchema.moduleContract17)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.ports.map(_.name) == Vector("cfg", "cfg_error", "in", "out"))
    assert(contract.reuseScope == ReuseScope.FamilyCore("sz3"))
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness.isInstanceOf[CorrectnessClass.AbsoluteErrorBound])
    assert(contract.maxOutputPerInput.contains(1))
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
  }

  it should "lock typed E, exact raw fallback, and the absolute-error guarantee" in {
    val contract = Sz3Binary32LinearQuantizerContracts.service
    val policy = contract.numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.nan == NaNPolicy.PreservePayload)
    assert(policy.infinity == InfinityPolicy.Preserve)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.signedZero == SignedZeroPolicy.NumericEqualCanonicalPositive)
    assert(policy.errorGuarantee == ErrorGuarantee.Absolute)
    assert(policy.errorBoundSource.contains(
      ErrorBoundSource.ConfigurationField(
        Sz3Binary32LinearQuantizerContracts.configSchema,
        "error_bound_bits"
      )
    ))
    assert(policy.inputDomains == Vector(ScopedNumericInputDomain(
      NumericFieldReference("cfg", "error_bound_bits"),
      NumericInputDomain.PositiveFiniteNonzero
    )))
    assert(policy.rejectEnforcement.contains(
      RejectEnforcement(
        statusOutput = Some("cfg_error"),
        fallback = Some(RejectFallback(
          "out", "modularhwcomp.fallback.exact-raw-sample"
        ))
      )
    ))
    val text = contract.ports.map(_.description).mkString(" ").toLowerCase
    Vector(
      "positive finite nonzero",
      "division",
      "proof",
      "abs(reconstructed-original)",
      "index zero",
      "preserves every original stored bit"
    ).foreach(phrase => assert(text.contains(phrase), phrase + ": " + text))
    assert(!text.contains("complete compressor"))
    assert(!text.contains("compression ratio"))
  }
}
