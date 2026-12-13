/*
 * ReMoZ | manifest | FramedFloatingDomainBoundaryContracts
 *
 * Native contracts for the exact framed finite-normal/side-bypass boundary.
 * - Methods: splitRecord, splitter, joiner.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.FloatingStoredPatternClassifier
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/**
  * Native contracts for the exact framed finite-normal/side-bypass boundary.
  *
  * The compound output uses the lane-aware framed numeric record vocabulary,
  * while this pair itself only classifies and routes stored patterns.
  * Typed fields and lane count remain part of compatibility, so equal-width
  * binary16 and bfloat16 records cannot connect directly.
  */
object FramedFloatingDomainBoundaryContracts {
  val splitterIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-floating-domain-splitter"
  )
  val joinerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-floating-domain-joiner"
  )
  val splitRecordSchema: String =
    "modularhwcomp.record.framed-floating-domain-split"

  private val frameData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )

  private def checked(format: ScalarFormat, lanes: Int): ScalarFormat = {
    val selected =
      FloatingStoredPatternClassifier.requireParameters(format).sourceFormat
    require(lanes >= 1, "framed floating-domain lanes must be positive")
    selected
  }

  private def scalar(
      format: ScalarFormat,
      lanes: Int
  ): PayloadType.Scalar = PayloadType.Scalar(
    format,
    lanes,
    ScalarEnvelope.FramedSampleBeat
  )

  /** Canonical lane-preserving compound record shared by both directions. */
  def splitRecord(
      format: ScalarFormat,
      lanes: Int
  ): PayloadType.FramedNumericRecord = {
    val source = checked(format, lanes)
    PayloadType.FramedNumericRecord(
      splitRecordSchema,
      Vector(
        NumericRecordField("finite_normal_bits", source),
        NumericRecordField("bypass_bits", source),
        NumericRecordField("bypass", ScalarFormat.UInt(1))
      ),
      lanes,
      parameters = Vector(
        RecordParameterBinding(
          "bypass-pattern-domain", "all-non-finite-normal-stored-patterns"),
        RecordParameterBinding(
          "finite-normal-pattern-domain", "finite-normal-stored-patterns")
      )
    )
  }

  private def parameters(
      format: ScalarFormat,
      lanes: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> format.canonicalName,
      "lanes" -> lanes.toString
    )

  def splitter(format: ScalarFormat, lanes: Int): ModuleContract = {
    val source = checked(format, lanes)
    ModuleContract(
      identity = splitterIdentity,
      displayName = "Exact framed floating finite-normal/domain splitter",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          scalar(source, lanes),
          frameData,
          "one framed SampleBeat whose active stored patterns occupy the " +
            "contiguous low-index prefix selected by nSamples; nSamples is " +
            "in [1, lanes] and every inactive input lane is canonical zero"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          splitRecord(source, lanes),
          frameData,
          "one exact lane-preserving record: finite normals occupy only the " +
            "same-lane finiteNormalBits field; signed zeros, subnormals, " +
            "infinities, and every NaN sign/payload occupy only the same-lane " +
            "bypassBits field and set bypassMask; unused and inactive fields " +
            "are canonical zero; beat order plus lane index preserves source " +
            "position, and nSamples and both frame markers are preserved; " +
            "this primitive performs no arithmetic, rounding, " +
            "canonicalization, compaction, capacity decision, or fallback"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(joinerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(source, lanes),
      numericOperationPolicy = None
    )
  }

  def joiner(format: ScalarFormat, lanes: Int): ModuleContract = {
    val source = checked(format, lanes)
    ModuleContract(
      identity = joinerIdentity,
      displayName = "Exact framed floating finite-normal/domain joiner",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          splitRecord(source, lanes),
          frameData,
          "one canonical lane-preserving split record; clear-mask active " +
            "lanes contain one finite-normal pattern and canonical-zero bypass, " +
            "set-mask lanes contain one exact non-finite-normal bypass pattern " +
            "and canonical-zero finite payload, and inactive lanes are zero"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          scalar(source, lanes),
          frameData,
          "the same-lane merge of finite-normal and exact side-bypass stored " +
            "patterns with nSamples and both frame markers preserved and " +
            "inactive output lanes canonical zero; direct splitter-to-joiner " +
            "composition is bit exact for all stored patterns; this primitive " +
            "performs no arithmetic, rounding, canonicalization, compaction, " +
            "capacity decision, or fallback"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(splitterIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(source, lanes),
      numericOperationPolicy = None
    )
  }
}
