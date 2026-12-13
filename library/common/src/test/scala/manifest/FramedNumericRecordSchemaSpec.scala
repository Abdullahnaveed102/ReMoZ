/*
 * ReMoZ | manifest | FramedNumericRecordSchemaSpec
 *
 * - Validate identity, lanes, fields, reserved names, and parameters.
 * - Require exact meaning while making only lane-count changes adaptable.
 */

package modularhwcomp.manifest.schema

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest._
import org.scalatest.flatspec.AnyFlatSpec

class FramedNumericRecordSchemaSpec extends AnyFlatSpec {
  behavior of "PayloadType.FramedNumericRecord"

  private val schemaIdentity = "example.numeric.framed-dyadic"
  private val laneFields = Vector(
    NumericRecordField("coefficient", ScalarFormat.SInt(25)),
    NumericRecordField("binary_exponent", ScalarFormat.SInt(9))
  )
  private val frameFields =
    Vector(NumericRecordField("scale_exponent", ScalarFormat.SInt(9)))
  private val parameters = Vector(
    RecordParameterBinding("canonical-form", "odd-coefficient"),
    RecordParameterBinding("shared-scale", "frame-invariant")
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )

  private def record(
      schema: String = schemaIdentity,
      lane: Vector[NumericRecordField] = laneFields,
      lanes: Int = 4,
      frame: Vector[NumericRecordField] = frameFields,
      bindings: Vector[RecordParameterBinding] = parameters
  ): PayloadType.FramedNumericRecord =
    PayloadType.FramedNumericRecord(schema, lane, lanes, frame, bindings)

  private val exactValuePolicy = NumericOperationPolicy(
    rounding = RoundingMode.Exact,
    nan = NaNPolicy.NotApplicable,
    infinity = InfinityPolicy.NotApplicable,
    subnormal = SubnormalPolicy.NotApplicable,
    signedZero = SignedZeroPolicy.NotApplicable,
    overflow = OverflowPolicy.NotApplicable,
    comparison = ComparisonPolicy.NotApplicable,
    intermediateFormat = ScalarFormat.SInt(64),
    errorGuarantee = ErrorGuarantee.ExactValue
  )

  private def contract(
      payload: PayloadType = record(),
      semantics: PortSemantics = frameData,
      policy: Option[NumericOperationPolicy] = None,
      correctness: CorrectnessClass = CorrectnessClass.Exact
  ): ModuleContract =
    ModuleContract(
      identity = ModuleIdentity.requireValid("example.numeric.framed-transform"),
      displayName = "Framed numeric transform",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          payload,
          semantics,
          "framed numeric input"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          payload,
          semantics,
          "framed numeric output"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = correctness,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      numericOperationPolicy = policy
    )

  it should "validate identity, lanes, fields, reserved names, and parameters" in {
    assertThrows[IllegalArgumentException](record(schema = "FramedDyadic"))
    assertThrows[IllegalArgumentException](record(lanes = 0))
    assertThrows[IllegalArgumentException](record(lane = Vector.empty))
    assertThrows[IllegalArgumentException](record(
      frame = Vector(NumericRecordField("coefficient", ScalarFormat.SInt(64)))
    ))
    assertThrows[IllegalArgumentException](record(
      lane = Vector(NumericRecordField("n_samples", ScalarFormat.UInt(4)))
    ))
    assertThrows[IllegalArgumentException](record(bindings = parameters.reverse))
    assertThrows[IllegalArgumentException](record(bindings = Vector(
      RecordParameterBinding("canonical-form", "odd-coefficient"),
      RecordParameterBinding("canonical-form", "unrestricted")
    )))
    assertThrows[IllegalArgumentException] {
      NumericRecordField(
        "opaque",
        ScalarFormat.Opaque(32, "example.opaque-value")
      )
    }
  }

  it should "require exact meaning while making only lane-count changes adaptable" in {
    assert(TypeCompatibility.payload(record(), record()) == TypeCompatibility.Direct)

    val laneMismatch = TypeCompatibility.payload(record(), record(lanes = 8))
    assert(laneMismatch.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(laneMismatch.toString.contains("lane adapter required"))

    val incompatible = Vector(
      record(schema = "example.numeric.other-dyadic"),
      record(lane = laneFields.updated(
        0,
        NumericRecordField("coefficient", ScalarFormat.SInt(26))
      )),
      record(frame = Vector(
        NumericRecordField("scale_exponent", ScalarFormat.SInt(10))
      )),
      record(bindings = Vector(
        RecordParameterBinding("canonical-form", "unrestricted"),
        RecordParameterBinding("shared-scale", "frame-invariant")
      ))
    )
    incompatible.foreach { sink =>
      val result = TypeCompatibility.payload(record(), sink)
      assert(result.isInstanceOf[TypeCompatibility.Incompatible], result.toString)
    }
    assert(TypeCompatibility.payload(
      record(),
      PayloadType.NumericRecord(schemaIdentity, laneFields)
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "gate framed records and exact-value vocabulary at schema 1.6" in {
    val current = ContractSchema.moduleContract
    val schema15 = current.copy(
      revision = SchemaRevision(1, 5),
      capabilities = current.capabilities -- Set(
        ContractSchema.framedNumericRecordsCapability,
        ContractSchema.numericExactValueGuaranteeCapability
      )
    )

    assert(current.revision == SchemaRevision(1, 6))
    assert(current.capabilities.contains(
      ContractSchema.framedNumericRecordsCapability))
    assert(current.capabilities.contains(
      ContractSchema.numericExactValueGuaranteeCapability))
    assertThrows[IllegalArgumentException](contract().copy(schema = schema15))
    assertThrows[IllegalArgumentException](contract().copy(
      schema = current.copy(
        capabilities =
          current.capabilities - ContractSchema.framedNumericRecordsCapability
      )
    ))

    val scalarPayload = PayloadType.Scalar(
      ScalarFormat.SInt(64),
      lanes = 1,
      ScalarEnvelope.FramedSampleBeat
    )
    val exactScalar = contract(
      payload = scalarPayload,
      policy = Some(exactValuePolicy)
    )
    assertThrows[IllegalArgumentException](exactScalar.copy(schema = schema15))
    assertThrows[IllegalArgumentException](exactScalar.copy(
      schema = current.copy(
        capabilities =
          current.capabilities - ContractSchema.numericExactValueGuaranteeCapability
      )
    ))
  }

  it should "enforce framed port semantics and exact-value numeric data flow" in {
    val valid = contract(policy = Some(exactValuePolicy))
    assert(CategoryContractPolicy.validate(valid).isEmpty)

    val invalidSemantics = valid.copy(ports = valid.ports.map(port =>
      port.copy(semantics = port.semantics.copy(
        transfer = TransferProtocol.Combinational
      ))
    ))
    assert(CategoryContractPolicy.validate(invalidSemantics)
      .exists(_.code == "framed-numeric-record-semantics"))

    assert(CategoryContractPolicy.validate(
      valid.copy(correctness = CorrectnessClass.Structural)
    ).exists(_.code == "numeric-exact-value-correctness"))

    val byteOutput = valid.copy(ports = valid.ports.map { port =>
      if (port.direction == PortDirection.Output)
        port.copy(payload = PayloadType.Bytes(1))
      else port
    })
    assert(CategoryContractPolicy.validate(byteOutput)
      .exists(_.code == "numeric-exact-value-data-flow"))
  }

  it should "include lane and shared fields in arithmetic-policy detection" in {
    val fixedFrameOnly = record(
      lane = Vector(NumericRecordField("code", ScalarFormat.UInt(16))),
      frame = Vector(
        NumericRecordField(
          "scale",
          ScalarFormat.Fixed(16, 8, signed = true)
        )
      )
    )
    val arithmetic = contract(payload = fixedFrameOnly).copy(
      category = ModuleCategory.QuantizationTransform
    )

    assert(CategoryContractPolicy.validate(arithmetic)
      .exists(_.code == "numeric-operation-policy-required"))
  }

  it should "fingerprint every compatibility-critical framed shape" in {
    val fingerprints = Vector(
      record(),
      record(lanes = 8),
      record(frame = Vector.empty),
      record(lane = laneFields.updated(
        0,
        NumericRecordField("coefficient", ScalarFormat.SInt(26))
      )),
      record(bindings = Vector(
        RecordParameterBinding("canonical-form", "unrestricted"),
        RecordParameterBinding("shared-scale", "frame-invariant")
      ))
    ).map(ElasticBufferContracts.payloadParameterValue)

    assert(fingerprints.distinct.size == fingerprints.size)
    assert(fingerprints.forall(_.startsWith("hex-")))
  }
}

