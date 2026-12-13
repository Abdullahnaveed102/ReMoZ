/*
 * ReMoZ | manifest | FramedBinary32DyadicContracts
 *
 * Native schema-1.6 contracts for the exact framed binary32/canonical-dyadic
 * representation boundary.
 * - Methods: domainRecord, dyadicRecord, encoder.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.Binary32DyadicConstants

/**
  * Native schema-1.6 contracts for the exact framed binary32/canonical-dyadic
  * representation boundary.
  *
  * Only finite normals are numerically decoded.  Every other IEEE stored
  * pattern remains in the exact same-lane bypass established by the floating
  * domain splitter.  The inverse accepts only the canonical finite-normal
  * dyadic image; it does not round arbitrary dyadics to binary32.
  */
object FramedBinary32DyadicContracts {
  val encoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-binary32-to-canonical-dyadic"
  )
  val decoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-canonical-dyadic-to-binary32"
  )
  val dyadicRecordSchema: String =
    "modularhwcomp.record.framed-binary32-canonical-dyadic-domain"

  private val frameData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )

  private def requireLanes(lanes: Int): Unit =
    require(lanes >= 1, "framed binary32 dyadic lanes must be positive")

  def domainRecord(lanes: Int): PayloadType.FramedNumericRecord = {
    requireLanes(lanes)
    FramedFloatingDomainBoundaryContracts.splitRecord(
      ScalarFormat.binary32,
      lanes
    )
  }

  /** Canonical lane-preserving exact dyadic plus exact bypass record. */
  def dyadicRecord(lanes: Int): PayloadType.FramedNumericRecord = {
    requireLanes(lanes)
    PayloadType.FramedNumericRecord(
      dyadicRecordSchema,
      Vector(
        NumericRecordField(
          "coefficient",
          ScalarFormat.SInt(Binary32DyadicConstants.CoefficientBits)
        ),
        NumericRecordField(
          "binary_exponent",
          ScalarFormat.SInt(Binary32DyadicConstants.ExponentBits)
        ),
        NumericRecordField("bypass_bits", ScalarFormat.binary32),
        NumericRecordField("bypass", ScalarFormat.UInt(1))
      ),
      lanes,
      parameters = Vector(
        RecordParameterBinding(
          "bypass-pattern-domain",
          "all-non-finite-normal-binary32-stored-patterns"
        ),
        RecordParameterBinding(
          "dyadic-normal-form",
          "nonzero-odd-signed-coefficient-times-power-of-two"
        ),
        RecordParameterBinding(
          "finite-normal-pattern-domain",
          "ieee-binary32-finite-normal"
        )
      )
    )
  }

  /**
    * Exact numeric-value policy for the finite path plus exact representation
    * preservation for all bypass classes.
    */
  val exactValuePolicy: NumericOperationPolicy = NumericOperationPolicy(
    rounding = RoundingMode.Exact,
    nan = NaNPolicy.PreservePayload,
    infinity = InfinityPolicy.Preserve,
    subnormal = SubnormalPolicy.PreserveGradual,
    signedZero = SignedZeroPolicy.PreserveDistinct,
    overflow = OverflowPolicy.NotApplicable,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.SInt(
      Binary32DyadicConstants.CoefficientBits),
    errorGuarantee = ErrorGuarantee.ExactValue
  )

  private def parameters(lanes: Int): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> ScalarFormat.binary32.canonicalName,
      "lanes" -> lanes.toString
    )

  def encoder(lanes: Int): ModuleContract = {
    requireLanes(lanes)
    ModuleContract(
      identity = encoderIdentity,
      displayName = "Exact framed binary32 to canonical dyadic",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          domainRecord(lanes),
          frameData,
          "one canonical lane-preserving binary32 domain record: clear-mask " +
            "active lanes contain finite-normal stored patterns, set-mask " +
            "lanes contain exact non-finite-normal bypass patterns, and all " +
            "unused and inactive fields are canonical zero"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          dyadicRecord(lanes),
          frameData,
          "the same framed positions, nSamples, and markers; every clear-mask " +
            "active lane is the unique exact value coefficient*2^binaryExponent " +
            "with a nonzero odd signed coefficient of magnitude at most " +
            "0xffffff and a signed exponent in [-149,127]; every set-mask " +
            "lane retains its original 32 stored bits exactly; placeholders " +
            "and inactive lanes are zero; no block scaling, quantization, " +
            "rounding, capacity decision, or raw fallback is performed"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(decoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(lanes),
      numericOperationPolicy = Some(exactValuePolicy)
    )
  }

  def decoder(lanes: Int): ModuleContract = {
    requireLanes(lanes)
    ModuleContract(
      identity = decoderIdentity,
      displayName = "Exact framed canonical dyadic to binary32",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          dyadicRecord(lanes),
          frameData,
          "one canonical dyadic-domain record; each clear-mask active lane " +
            "must be a nonzero odd coefficient and signed exponent whose " +
            "exact value is an IEEE binary32 finite normal; each set-mask " +
            "lane must contain zero numeric placeholders and one exact " +
            "non-finite-normal binary32 stored pattern"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          domainRecord(lanes),
          frameData,
          "the exact reciprocal binary32 domain record with lane positions, " +
            "nSamples, frame markers, finite-normal stored bits, and every " +
            "bypass sign/payload bit preserved; encoder-to-decoder composition " +
            "is bit exact; this restricted inverse rejects malformed records " +
            "and never rounds arbitrary dyadics, creates subnormals, saturates, " +
            "selects capacity, or owns whole-block raw fallback"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(encoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(lanes),
      numericOperationPolicy = Some(exactValuePolicy)
    )
  }
}
