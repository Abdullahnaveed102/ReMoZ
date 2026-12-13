/*
 * ReMoZ | manifest | NumericOperationPolicySpec
 *
 * - Publish the complete canonical stable ID vocabulary.
 * - Retain an explicit intermediate representation and typed bound source.
 */

package modularhwcomp.manifest.schema

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema.ErrorBoundSource.{
  ConfigurationField,
  ConstantRational
}
import org.scalatest.flatspec.AnyFlatSpec

class NumericOperationPolicySpec extends AnyFlatSpec {
  behavior of "NumericOperationPolicy"

  private val exact = NumericOperationPolicy(
    rounding = RoundingMode.Exact,
    nan = NaNPolicy.PreservePayload,
    infinity = InfinityPolicy.Preserve,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.Reject,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.binary32,
    errorGuarantee = ErrorGuarantee.ExactBits
  )

  it should "publish the complete canonical stable ID vocabulary" in {
    assert(RoundingMode.all.map(_.id) == Vector(
      "exact",
      "nearest-ties-even",
      "nearest-ties-away",
      "toward-zero",
      "toward-positive",
      "toward-negative"
    ))
    assert(NaNPolicy.all.map(_.id) == Vector(
      "reject",
      "preserve-payload",
      "canonicalize-quiet",
      "ieee-propagate",
      "not-applicable"
    ))
    assert(InfinityPolicy.all.map(_.id) == Vector(
      "reject",
      "preserve",
      "ieee-propagate",
      "saturate-finite",
      "not-applicable"
    ))
    assert(SubnormalPolicy.all.map(_.id) == Vector(
      "preserve-gradual",
      "flush-to-signed-zero",
      "reject",
      "not-applicable"
    ))
    assert(SignedZeroPolicy.all.map(_.id) == Vector(
      "preserve-distinct",
      "numeric-equal-canonical-positive",
      "reject",
      "result-sign-canonical-exact-zero-positive",
      "not-applicable"
    ))
    assert(OverflowPolicy.all.map(_.id) == Vector(
      "reject",
      "to-infinity",
      "saturate-finite",
      "not-applicable"
    ))
    assert(ComparisonPolicy.all.map(_.id) == Vector(
      "not-applicable",
      "ieee-partial-order",
      "ieee-total-order",
      "stored-bit-order",
      "decoded-numeric-order"
    ))
    assert(ErrorGuarantee.all.map(_.id) == Vector(
      "exact-bits",
      "exact-value",
      "absolute",
      "relative",
      "ulp",
      "predicate-exact",
      "correctly-rounded"
    ))
  }

  it should "retain an explicit intermediate representation and typed bound source" in {
    val constant = exact.copy(
      rounding = RoundingMode.NearestTiesEven,
      errorGuarantee = ErrorGuarantee.Absolute,
      errorBoundSource = Some(ConstantRational(BigInt(1), BigInt(1024)))
    )
    val configured = constant.copy(
      intermediateFormat = ScalarFormat.BFloat16,
      errorGuarantee = ErrorGuarantee.Relative,
      errorBoundSource = Some(ConfigurationField(
        "modularhwcomp.record.absolute-error-config",
        "error_bound"
      ))
    )

    assert(constant.intermediateFormat == ScalarFormat.binary32)
    assert(constant.errorBoundSource.contains(ConstantRational(1, 1024)))
    assert(configured.intermediateFormat == ScalarFormat.BFloat16)
    assert(configured.errorGuarantee == ErrorGuarantee.Relative)
  }

  it should "reject zero or negative rational bounds and noncanonical field references" in {
    intercept[IllegalArgumentException] {
      ConstantRational(BigInt(0), BigInt(1))
    }
    intercept[IllegalArgumentException] {
      ConstantRational(BigInt(-1), BigInt(2))
    }
    intercept[IllegalArgumentException] {
      ConstantRational(BigInt(1), BigInt(0))
    }
    intercept[IllegalArgumentException] {
      ConfigurationField("InvalidSchema", "error_bound")
    }
    intercept[IllegalArgumentException] {
      ConfigurationField("modularhwcomp.record.config", "error-bound")
    }
  }

  it should "require a typed bound source for every non-exact guarantee" in {
    Vector[ErrorGuarantee](
      ErrorGuarantee.Absolute,
      ErrorGuarantee.Relative,
      ErrorGuarantee.Ulp
    ).foreach { guarantee =>
      intercept[IllegalArgumentException] {
        exact.copy(errorGuarantee = guarantee, errorBoundSource = None)
      }
    }
    intercept[IllegalArgumentException] {
      exact.copy(errorBoundSource = Some(ConstantRational(BigInt(1), BigInt(1))))
    }
  }

  it should "reject value-changing behavior under an exact-bits guarantee" in {
    val impossible = Vector[() => NumericOperationPolicy](
      () => exact.copy(rounding = RoundingMode.NearestTiesEven),
      () => exact.copy(nan = NaNPolicy.CanonicalizeQuiet),
      () => exact.copy(subnormal = SubnormalPolicy.FlushToSignedZero),
      () => exact.copy(
        signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive
      ),
      () => exact.copy(infinity = InfinityPolicy.SaturateFinite),
      () => exact.copy(overflow = OverflowPolicy.ToInfinity),
      () => exact.copy(overflow = OverflowPolicy.SaturateFinite)
    )

    impossible.foreach { build =>
      intercept[IllegalArgumentException] {
        build()
      }
    }
  }

  it should "distinguish exact numeric value from exact stored bits" in {
    val exactValue = exact.copy(
      nan = NaNPolicy.CanonicalizeQuiet,
      signedZero = SignedZeroPolicy.NumericEqualCanonicalPositive,
      errorGuarantee = ErrorGuarantee.ExactValue
    )

    assert(exactValue.usesExactValueGuarantee)
    assert(!exact.usesExactValueGuarantee)
    assert(exactValue.errorBoundSource.isEmpty)
    Vector[() => NumericOperationPolicy](
      () => exactValue.copy(rounding = RoundingMode.NearestTiesEven),
      () => exactValue.copy(subnormal = SubnormalPolicy.FlushToSignedZero),
      () => exactValue.copy(infinity = InfinityPolicy.SaturateFinite),
      () => exactValue.copy(overflow = OverflowPolicy.ToInfinity),
      () => exactValue.copy(overflow = OverflowPolicy.SaturateFinite),
      () => exactValue.copy(
        errorBoundSource = Some(ConstantRational(BigInt(1), BigInt(2)))
      )
    ).foreach { build =>
      intercept[IllegalArgumentException] {
        build()
      }
    }
  }

  it should "reject an opaque intermediate representation" in {
    intercept[IllegalArgumentException] {
      exact.copy(
        intermediateFormat = ScalarFormat.Opaque(32, "example.opaque-format")
      )
    }
  }
  it should "reject null typed bound values" in {
    intercept[IllegalArgumentException] {
      ConstantRational(null.asInstanceOf[BigInt], BigInt(1))
    }
    intercept[IllegalArgumentException] {
      ConstantRational(BigInt(1), null.asInstanceOf[BigInt])
    }
    intercept[IllegalArgumentException] {
      exact.copy(
        errorGuarantee = ErrorGuarantee.Absolute,
        errorBoundSource = Some(null.asInstanceOf[ErrorBoundSource])
      )
    }
  }

  it should "express fixed-point exact predicates without floating-only semantics" in {
    val fixed = NumericOperationPolicy(
      rounding = RoundingMode.Exact,
      nan = NaNPolicy.NotApplicable,
      infinity = InfinityPolicy.NotApplicable,
      subnormal = SubnormalPolicy.NotApplicable,
      signedZero = SignedZeroPolicy.NotApplicable,
      overflow = OverflowPolicy.NotApplicable,
      comparison = ComparisonPolicy.DecodedNumericOrder,
      intermediateFormat = ScalarFormat.Fixed(16, 8, signed = true),
      errorGuarantee = ErrorGuarantee.PredicateExact
    )

    assert(!fixed.hasReject)
    assert(fixed.usesApplicabilityEnforcement)
    intercept[IllegalArgumentException] {
      fixed.copy(rounding = RoundingMode.NearestTiesEven)
    }
    intercept[IllegalArgumentException] {
      fixed.copy(comparison = ComparisonPolicy.NotApplicable)
    }
    intercept[IllegalArgumentException] {
      fixed.copy(overflow = OverflowPolicy.Reject)
    }
    intercept[IllegalArgumentException] {
      fixed.copy(
        errorBoundSource = Some(ConstantRational(BigInt(1), BigInt(2)))
      )
    }
  }

  it should "type and validate every declared reject-enforcement mechanism" in {
    val status = RejectEnforcement(statusOutput = Some("exception_status"))
    val guard = RejectEnforcement(guardInput = Some("domain_guard"))
    val fallback = RejectEnforcement(fallback = Some(RejectFallback(
      "raw_fallback",
      "modularhwcomp.fallback.exact-raw-sample"
    )))

    assert(exact.hasReject)
    assert(exact.copy(rejectEnforcement = Some(status)).usesApplicabilityEnforcement)
    assert(guard.guardInput.contains("domain_guard"))
    assert(fallback.fallback.exists(_.outputPort == "raw_fallback"))
    intercept[IllegalArgumentException] { RejectEnforcement() }
    intercept[IllegalArgumentException] {
      RejectEnforcement(statusOutput = Some("BadPort"))
    }
    intercept[IllegalArgumentException] {
      RejectFallback("raw_fallback", "InvalidIdentity")
    }
    intercept[IllegalArgumentException] {
      RejectEnforcement(fallback = Some(null.asInstanceOf[RejectFallback]))
    }
    intercept[IllegalArgumentException] {
      exact.copy(rejectEnforcement = null)
    }
  }

  it should "type destination-referenced correct rounding without inventing an infinite-result ULP bound" in {
    val destination = NumericFieldReference("out", "stored_bits")
    val policy = NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.NotApplicable,
      infinity = InfinityPolicy.NotApplicable,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.ResultSignCanonicalExactZeroPositive,
      overflow = OverflowPolicy.ToInfinity,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.SInt(64),
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(destination)
    )

    assert(policy.correctlyRoundedDestination.contains(destination))
    assert(policy.errorBoundSource.isEmpty)
    assert(policy.usesScopedNumericSemantics)
    intercept[IllegalArgumentException] {
      policy.copy(correctlyRoundedDestination = None)
    }
    intercept[IllegalArgumentException] {
      policy.copy(
        errorBoundSource = Some(ConstantRational(BigInt(1), BigInt(2)))
      )
    }
    intercept[IllegalArgumentException] {
      exact.copy(correctlyRoundedDestination = Some(destination))
    }
  }

  it should "scope exact predicate domains and its validity predicate and status fields" in {
    val original = NumericFieldReference("in", "original_bits")
    val reconstructed = NumericFieldReference("in", "reconstructed_bits")
    val errorBound = NumericFieldReference("in", "error_bound_bits")
    val proof = PredicateResultReference(
      proofValid = NumericFieldReference("out", "proof_valid"),
      predicate = NumericFieldReference("out", "pass"),
      status = NumericFieldReference("out", "status")
    )
    val policy = NumericOperationPolicy(
      rounding = RoundingMode.Exact,
      nan = NaNPolicy.Reject,
      infinity = InfinityPolicy.Reject,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.Reject,
      overflow = OverflowPolicy.NotApplicable,
      comparison = ComparisonPolicy.DecodedNumericOrder,
      intermediateFormat = ScalarFormat.Fixed(320, 149, signed = false),
      errorGuarantee = ErrorGuarantee.PredicateExact,
      rejectEnforcement = Some(RejectEnforcement(statusOutput = Some("out"))),
      inputDomains = Vector(
        ScopedNumericInputDomain(original, NumericInputDomain.FiniteNormal),
        ScopedNumericInputDomain(
          reconstructed,
          NumericInputDomain.FiniteNormal
        ),
        ScopedNumericInputDomain(
          errorBound,
          NumericInputDomain.PositiveFiniteNonzero
        )
      ),
      predicateResult = Some(proof)
    )

    assert(policy.inputDomains.map(_.field).toSet ==
      Set(original, reconstructed, errorBound))
    assert(policy.predicateResult.contains(proof))
    assert(policy.hasReject)
    assert(policy.errorBoundSource.isEmpty)
    assert(policy.usesScopedNumericSemantics)
    intercept[IllegalArgumentException] {
      policy.copy(inputDomains = policy.inputDomains :+ policy.inputDomains.head)
    }
    intercept[IllegalArgumentException] {
      PredicateResultReference(
        proofValid = proof.proofValid,
        predicate = proof.proofValid,
        status = proof.status
      )
    }
  }
}
