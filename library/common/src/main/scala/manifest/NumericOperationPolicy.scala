/*
 * ReMoZ | manifest | NumericOperationPolicy
 *
 * Complete arithmetic semantics for a native numeric module contract.
 * - Methods: hasReject, usesApplicabilityEnforcement, usesExactValueGuarantee.
 */

package modularhwcomp.manifest.schema

import modularhwcomp.api.ScalarFormat

/** Stable rounding semantics for one numeric operation. */
sealed trait RoundingMode { def id: String }
object RoundingMode {
  case object Exact extends RoundingMode { override val id: String = "exact" }
  case object NearestTiesEven extends RoundingMode {
    override val id: String = "nearest-ties-even"
  }
  case object NearestTiesAway extends RoundingMode {
    override val id: String = "nearest-ties-away"
  }
  case object TowardZero extends RoundingMode {
    override val id: String = "toward-zero"
  }
  case object TowardPositive extends RoundingMode {
    override val id: String = "toward-positive"
  }
  case object TowardNegative extends RoundingMode {
    override val id: String = "toward-negative"
  }

  val all: Vector[RoundingMode] = Vector(
    Exact,
    NearestTiesEven,
    NearestTiesAway,
    TowardZero,
    TowardPositive,
    TowardNegative
  )
}

/** Stable behavior for NaN operands accepted by the operation. */
sealed trait NaNPolicy { def id: String }
object NaNPolicy {
  case object Reject extends NaNPolicy { override val id: String = "reject" }
  case object PreservePayload extends NaNPolicy {
    override val id: String = "preserve-payload"
  }
  case object CanonicalizeQuiet extends NaNPolicy {
    override val id: String = "canonicalize-quiet"
  }
  case object IeeePropagate extends NaNPolicy {
    override val id: String = "ieee-propagate"
  }
  case object NotApplicable extends NaNPolicy {
    override val id: String = "not-applicable"
  }

  val all: Vector[NaNPolicy] = Vector(
    Reject,
    PreservePayload,
    CanonicalizeQuiet,
    IeeePropagate,
    NotApplicable
  )
}

/** Stable behavior for infinity operands accepted by the operation. */
sealed trait InfinityPolicy { def id: String }
object InfinityPolicy {
  case object Reject extends InfinityPolicy { override val id: String = "reject" }
  case object Preserve extends InfinityPolicy { override val id: String = "preserve" }
  case object IeeePropagate extends InfinityPolicy {
    override val id: String = "ieee-propagate"
  }
  case object SaturateFinite extends InfinityPolicy {
    override val id: String = "saturate-finite"
  }
  case object NotApplicable extends InfinityPolicy {
    override val id: String = "not-applicable"
  }

  val all: Vector[InfinityPolicy] = Vector(
    Reject,
    Preserve,
    IeeePropagate,
    SaturateFinite,
    NotApplicable
  )
}

/** Stable behavior for subnormal inputs and results. */
sealed trait SubnormalPolicy { def id: String }
object SubnormalPolicy {
  case object PreserveGradual extends SubnormalPolicy {
    override val id: String = "preserve-gradual"
  }
  case object FlushToSignedZero extends SubnormalPolicy {
    override val id: String = "flush-to-signed-zero"
  }
  case object Reject extends SubnormalPolicy { override val id: String = "reject" }
  case object NotApplicable extends SubnormalPolicy {
    override val id: String = "not-applicable"
  }

  val all: Vector[SubnormalPolicy] = Vector(
    PreserveGradual,
    FlushToSignedZero,
    Reject,
    NotApplicable
  )
}

/** Stable behavior for the two IEEE zero encodings. */
sealed trait SignedZeroPolicy { def id: String }
object SignedZeroPolicy {
  case object PreserveDistinct extends SignedZeroPolicy {
    override val id: String = "preserve-distinct"
  }
  case object NumericEqualCanonicalPositive extends SignedZeroPolicy {
    override val id: String = "numeric-equal-canonical-positive"
  }
  case object Reject extends SignedZeroPolicy { override val id: String = "reject" }
  /** Exact zero becomes +0; a rounded nonzero result retains its source sign. */
  case object ResultSignCanonicalExactZeroPositive extends SignedZeroPolicy {
    override val id: String = "result-sign-canonical-exact-zero-positive"
  }
  case object NotApplicable extends SignedZeroPolicy {
    override val id: String = "not-applicable"
  }

  val all: Vector[SignedZeroPolicy] = Vector(
    PreserveDistinct,
    NumericEqualCanonicalPositive,
    Reject,
    ResultSignCanonicalExactZeroPositive,
    NotApplicable
  )
}

/** Stable behavior when a finite result is outside its destination range. */
sealed trait OverflowPolicy { def id: String }
object OverflowPolicy {
  case object Reject extends OverflowPolicy { override val id: String = "reject" }
  case object ToInfinity extends OverflowPolicy {
    override val id: String = "to-infinity"
  }
  case object SaturateFinite extends OverflowPolicy {
    override val id: String = "saturate-finite"
  }
  case object NotApplicable extends OverflowPolicy {
    override val id: String = "not-applicable"
  }

  val all: Vector[OverflowPolicy] =
    Vector(Reject, ToInfinity, SaturateFinite, NotApplicable)
}

/** Stable ordering semantics when the operation performs comparisons. */
sealed trait ComparisonPolicy { def id: String }
object ComparisonPolicy {
  case object NotApplicable extends ComparisonPolicy {
    override val id: String = "not-applicable"
  }
  case object IeeePartialOrder extends ComparisonPolicy {
    override val id: String = "ieee-partial-order"
  }
  case object IeeeTotalOrder extends ComparisonPolicy {
    override val id: String = "ieee-total-order"
  }
  case object StoredBitOrder extends ComparisonPolicy {
    override val id: String = "stored-bit-order"
  }
  case object DecodedNumericOrder extends ComparisonPolicy {
    override val id: String = "decoded-numeric-order"
  }

  val all: Vector[ComparisonPolicy] = Vector(
    NotApplicable,
    IeeePartialOrder,
    IeeeTotalOrder,
    StoredBitOrder,
    DecodedNumericOrder
  )
}

/** Machine-readable class of error guaranteed by the operation. */
sealed trait ErrorGuarantee { def id: String }
object ErrorGuarantee {
  case object ExactBits extends ErrorGuarantee {
    override val id: String = "exact-bits"
  }
  case object ExactValue extends ErrorGuarantee {
    override val id: String = "exact-value"
  }
  case object Absolute extends ErrorGuarantee { override val id: String = "absolute" }
  case object Relative extends ErrorGuarantee { override val id: String = "relative" }
  case object Ulp extends ErrorGuarantee { override val id: String = "ulp" }
  case object PredicateExact extends ErrorGuarantee {
    override val id: String = "predicate-exact"
  }
  /** The referenced destination field is the exact result of the named rounding mode. */
  case object CorrectlyRounded extends ErrorGuarantee {
    override val id: String = "correctly-rounded"
  }

  val all: Vector[ErrorGuarantee] =
    Vector(
      ExactBits,
      ExactValue,
      Absolute,
      Relative,
      Ulp,
      PredicateExact,
      CorrectlyRounded
    )
}

/** One exact numeric field on a named physical contract port. */
final case class NumericFieldReference(portName: String, fieldName: String) {
  private def valid(value: String): Boolean =
    value != null && value.matches("[a-z][a-z0-9_]*")
  require(valid(portName), s"numeric field port '$portName' must be lowercase snake_case")
  require(valid(fieldName), s"numeric field '$fieldName' must be lowercase snake_case")
}

/** Machine-readable accepted domain for one floating input field. */
sealed trait NumericInputDomain { def id: String }
object NumericInputDomain {
  /** Either sign and any finite IEEE encoding, including both zeros and subnormals. */
  case object Finite extends NumericInputDomain {
    override val id: String = "finite"
  }
  /** Either sign, nonzero, finite, and encoded with a nonzero IEEE exponent. */
  case object FiniteNormal extends NumericInputDomain {
    override val id: String = "finite-normal"
  }
  /** Positive, finite, and nonzero; normal and subnormal encodings are accepted. */
  case object PositiveFiniteNonzero extends NumericInputDomain {
    override val id: String = "positive-finite-nonzero"
  }

  /** Finite numeric value greater than or equal to zero; both IEEE zero encodings are accepted. */
  case object NonnegativeFinite extends NumericInputDomain {
    override val id: String = "nonnegative-finite"
  }

  val all: Vector[NumericInputDomain] =
    Vector(Finite, FiniteNormal, PositiveFiniteNonzero, NonnegativeFinite)
}

/** Input-field domain whose scope overrides a module-global exception class. */
final case class ScopedNumericInputDomain(
    field: NumericFieldReference,
    domain: NumericInputDomain
) {
  require(field != null, "scoped numeric input field cannot be null")
  require(domain != null, "scoped numeric input domain cannot be null")
}

/** Typed fields carrying one validity-gated predicate and its status. */
final case class PredicateResultReference(
    proofValid: NumericFieldReference,
    predicate: NumericFieldReference,
    status: NumericFieldReference
) {
  require(
    proofValid != null && predicate != null && status != null,
    "predicate-result field references cannot be null"
  )
  require(
    Set(proofValid, predicate, status).size == 3,
    "predicate validity, predicate, and status must reference distinct fields"
  )
}

/** A deterministic data-path fallback used when a policy rejects an input. */
final case class RejectFallback(outputPort: String, behaviorIdentity: String) {
  require(
    outputPort != null && outputPort.matches("[a-z][a-z0-9_]*"),
    s"reject fallback output port '$outputPort' must be lowercase snake_case"
  )
  require(
    ModuleIdentity.isCanonical(behaviorIdentity),
    s"reject fallback behavior identity '$behaviorIdentity' is not canonical"
  )
}

/**
  * Structurally checkable handling for values rejected by a numeric policy.
  *
  * A module may rely on a typed guard input, expose a status output, route the
  * original value to a deterministic fallback, or combine these mechanisms.
  * Functional evidence is still required before any production claim.
  */
final case class RejectEnforcement(
    guardInput: Option[String] = None,
    statusOutput: Option[String] = None,
    fallback: Option[RejectFallback] = None
) {
  require(
    guardInput != null && statusOutput != null && fallback != null &&
      guardInput.forall(_ != null) && statusOutput.forall(_ != null) &&
      fallback.forall(_ != null),
    "reject-enforcement options cannot be null and cannot contain null"
  )
  private def requirePortName(value: String, label: String): Unit =
    require(
      value != null && value.matches("[a-z][a-z0-9_]*"),
      s"reject $label port '$value' must be lowercase snake_case"
    )
  guardInput.foreach(requirePortName(_, "guard-input"))
  statusOutput.foreach(requirePortName(_, "status-output"))
  require(
    guardInput.nonEmpty || statusOutput.nonEmpty || fallback.nonEmpty,
    "reject enforcement must declare a guard, status output, or fallback"
  )
}

/** Typed source of an absolute, relative, or ULP error bound. */
sealed trait ErrorBoundSource
object ErrorBoundSource {
  /** Positive exact rational; its denominator is deliberately not normalized. */
  final case class ConstantRational(numerator: BigInt, denominator: BigInt)
      extends ErrorBoundSource {
    require(numerator != null && numerator > 0, "constant rational error-bound numerator must be positive")
    require(denominator != null && denominator > 0, "constant rational error-bound denominator must be positive")
  }

  /** Field in a typed configuration record that supplies the runtime bound. */
  final case class ConfigurationField(
      recordSchemaId: String,
      fieldName: String
  ) extends ErrorBoundSource {
    require(
      ModuleIdentity.isCanonical(recordSchemaId),
      s"error-bound record schema ID '$recordSchemaId' is not canonical"
    )
    require(
      fieldName != null && fieldName.matches("[a-z][a-z0-9_]*"),
      s"error-bound configuration field '$fieldName' must be lowercase snake_case"
    )
  }
}

/**
  * Complete arithmetic semantics for a native numeric module contract.
  *
  * [[ScalarFormat]] remains representation-only. In particular,
  * intermediateFormat records the representation used between arithmetic
  * steps without assigning rounding or exceptional-value behavior to that
  * representation globally.
  */
final case class NumericOperationPolicy(
    rounding: RoundingMode,
    nan: NaNPolicy,
    infinity: InfinityPolicy,
    subnormal: SubnormalPolicy,
    signedZero: SignedZeroPolicy,
    overflow: OverflowPolicy,
    comparison: ComparisonPolicy,
    intermediateFormat: ScalarFormat,
    errorGuarantee: ErrorGuarantee,
    errorBoundSource: Option[ErrorBoundSource] = None,
    rejectEnforcement: Option[RejectEnforcement] = None,
    correctlyRoundedDestination: Option[NumericFieldReference] = None,
    inputDomains: Vector[ScopedNumericInputDomain] = Vector.empty,
    predicateResult: Option[PredicateResultReference] = None
) {
  require(rounding != null, "numeric rounding policy cannot be null")
  require(nan != null, "numeric NaN policy cannot be null")
  require(infinity != null, "numeric infinity policy cannot be null")
  require(subnormal != null, "numeric subnormal policy cannot be null")
  require(signedZero != null, "numeric signed-zero policy cannot be null")
  require(overflow != null, "numeric overflow policy cannot be null")
  require(comparison != null, "numeric comparison policy cannot be null")
  require(
    intermediateFormat != null && intermediateFormat.isNumeric,
    "numeric intermediate format must have numeric semantics"
  )
  require(errorGuarantee != null, "numeric error guarantee cannot be null")
  require(
    errorBoundSource != null && errorBoundSource.forall(_ != null),
    "numeric error-bound source option cannot be null and cannot contain null"
  )
  require(
    rejectEnforcement != null && rejectEnforcement.forall(_ != null),
    "reject-enforcement option cannot be null and cannot contain null"
  )
  require(
    correctlyRoundedDestination != null &&
      correctlyRoundedDestination.forall(_ != null),
    "correctly-rounded destination cannot be null or contain null"
  )
  require(
    inputDomains != null && inputDomains.forall(_ != null),
    "scoped numeric input domains cannot be null or contain null"
  )
  require(
    inputDomains.map(_.field).distinct.size == inputDomains.size,
    "scoped numeric input domains must reference unique fields"
  )
  require(
    predicateResult != null && predicateResult.forall(_ != null),
    "predicate-result reference cannot be null or contain null"
  )
  private val exactGuarantee =
    errorGuarantee == ErrorGuarantee.ExactBits ||
      errorGuarantee == ErrorGuarantee.ExactValue ||
      errorGuarantee == ErrorGuarantee.PredicateExact ||
      errorGuarantee == ErrorGuarantee.CorrectlyRounded
  require(
    exactGuarantee || errorBoundSource.nonEmpty,
    "a non-exact numeric error guarantee requires a typed bound source"
  )
  require(
    !exactGuarantee || errorBoundSource.isEmpty,
    "an exact guarantee cannot carry an error-bound source"
  )
  require(
    errorGuarantee != ErrorGuarantee.ExactBits ||
      nan != NaNPolicy.CanonicalizeQuiet,
    "an exact-bits guarantee cannot canonicalize NaNs"
  )
  require(
    errorGuarantee != ErrorGuarantee.ExactBits ||
      subnormal != SubnormalPolicy.FlushToSignedZero,
    "an exact-bits guarantee cannot flush subnormals"
  )
  require(
    errorGuarantee != ErrorGuarantee.ExactBits ||
      rounding == RoundingMode.Exact,
    "an exact-bits guarantee requires exact rounding"
  )
  require(
    errorGuarantee != ErrorGuarantee.ExactBits ||
      Set[SignedZeroPolicy](
        SignedZeroPolicy.PreserveDistinct,
        SignedZeroPolicy.NotApplicable
      ).contains(signedZero),
    "an exact-bits guarantee cannot canonicalize signed zero"
  )
  require(
    errorGuarantee != ErrorGuarantee.ExactBits ||
      infinity != InfinityPolicy.SaturateFinite,
    "an exact-bits guarantee cannot saturate infinities"
  )
  require(
    errorGuarantee != ErrorGuarantee.ExactBits ||
      Set[OverflowPolicy](OverflowPolicy.Reject, OverflowPolicy.NotApplicable)
        .contains(overflow),
    "an exact-bits guarantee requires rejecting or inapplicable value-changing overflow"
  )
  require(
    errorGuarantee != ErrorGuarantee.ExactValue ||
      rounding == RoundingMode.Exact,
    "an exact-value guarantee requires exact rounding"
  )
  require(
    errorGuarantee != ErrorGuarantee.ExactValue ||
      subnormal != SubnormalPolicy.FlushToSignedZero,
    "an exact-value guarantee cannot flush subnormals"
  )
  require(
    errorGuarantee != ErrorGuarantee.ExactValue ||
      infinity != InfinityPolicy.SaturateFinite,
    "an exact-value guarantee cannot saturate infinities"
  )
  require(
    errorGuarantee != ErrorGuarantee.ExactValue ||
      Set[OverflowPolicy](OverflowPolicy.Reject, OverflowPolicy.NotApplicable)
        .contains(overflow),
    "an exact-value guarantee requires rejecting or inapplicable value-changing overflow"
  )
  require(
    errorGuarantee != ErrorGuarantee.PredicateExact ||
      rounding == RoundingMode.Exact,
    "a predicate-exact guarantee requires exact rounding"
  )
  require(
    errorGuarantee != ErrorGuarantee.PredicateExact ||
      comparison != ComparisonPolicy.NotApplicable,
    "a predicate-exact guarantee requires an explicit comparison policy"
  )
  require(
    errorGuarantee != ErrorGuarantee.PredicateExact ||
      overflow == OverflowPolicy.NotApplicable,
    "a predicate-exact guarantee requires inapplicable result overflow"
  )
  require(
    (errorGuarantee == ErrorGuarantee.CorrectlyRounded) ==
      correctlyRoundedDestination.nonEmpty,
    "a correctly-rounded guarantee requires exactly one destination field reference"
  )
  require(
    errorGuarantee == ErrorGuarantee.PredicateExact || predicateResult.isEmpty,
    "predicate-result fields require a predicate-exact guarantee"
  )

  /** True when at least one accepted-domain or exceptional class is rejected. */
  def hasReject: Boolean =
    nan == NaNPolicy.Reject || infinity == InfinityPolicy.Reject ||
      subnormal == SubnormalPolicy.Reject || signedZero == SignedZeroPolicy.Reject ||
      overflow == OverflowPolicy.Reject || inputDomains.nonEmpty

  /** True when this value uses vocabulary introduced by schema revision 1.5. */
  def usesApplicabilityEnforcement: Boolean =
    nan == NaNPolicy.NotApplicable ||
      infinity == InfinityPolicy.NotApplicable ||
      subnormal == SubnormalPolicy.NotApplicable ||
      signedZero == SignedZeroPolicy.NotApplicable ||
      overflow == OverflowPolicy.NotApplicable ||
      comparison == ComparisonPolicy.DecodedNumericOrder ||
      errorGuarantee == ErrorGuarantee.PredicateExact ||
      rejectEnforcement.nonEmpty

  /** True when this value uses vocabulary introduced by schema revision 1.6. */
  def usesExactValueGuarantee: Boolean =
    errorGuarantee == ErrorGuarantee.ExactValue

  /** True when this value uses vocabulary introduced by schema revision 1.7. */
  def usesScopedNumericSemantics: Boolean =
    errorGuarantee == ErrorGuarantee.CorrectlyRounded ||
      correctlyRoundedDestination.nonEmpty || inputDomains.nonEmpty ||
      predicateResult.nonEmpty || signedZero == SignedZeroPolicy.Reject ||
      signedZero == SignedZeroPolicy.ResultSignCanonicalExactZeroPositive
}
