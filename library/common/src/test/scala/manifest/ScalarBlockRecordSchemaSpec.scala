/*
 * ReMoZ | manifest | ScalarBlockRecordSchemaSpec
 *
 * - Accept numeric and opaque formats without collapsing their identity.
 * - Strictly validate schema identity, capacity, and parameter order.
 */

package modularhwcomp.manifest.schema

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest._
import org.scalatest.flatspec.AnyFlatSpec

class ScalarBlockRecordSchemaSpec extends AnyFlatSpec {
  behavior of "PayloadType.ScalarBlockRecord"

  private val recordSchema = "example.record.scalar-block"
  private val parameters = Vector(
    RecordParameterBinding("bitmap-indexing", "bit-i-matches-position-i"),
    RecordParameterBinding("distinguished-zero", "all-zero-stored-pattern")
  )
  private val blockData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  private def record(
      element: ScalarFormat =
        ScalarFormat.Opaque(16, "example.format.opaque-sample"),
      maxElements: Int = 64,
      schemaIdentity: String = recordSchema,
      bindings: Vector[RecordParameterBinding] = parameters
  ): PayloadType.ScalarBlockRecord =
    PayloadType.ScalarBlockRecord(
      schemaIdentity,
      element,
      maxElements,
      bindings
    )

  private def contract(
      schema: SchemaDescriptor = ContractSchema.moduleContract,
      category: ModuleCategory = ModuleCategory.BitstreamEntropy
  ): ModuleContract =
    ModuleContract(
      identity = ModuleIdentity.requireValid("example.module.scalar-block-transform"),
      displayName = "Scalar block transform",
      schema = schema,
      contractRevision = SchemaRevision(1, 0),
      category = category,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          record(),
          blockData,
          "stored-pattern semantic block input"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          record(),
          blockData,
          "stored-pattern semantic block output"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive
    )

  it should "accept numeric and opaque formats without collapsing their identity" in {
    val formats = Vector[ScalarFormat](
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.Fixed(16, 8, signed = true),
      ScalarFormat.binary16,
      ScalarFormat.binary32,
      ScalarFormat.BFloat16,
      ScalarFormat.Opaque(16, "example.format.opaque-sample")
    )

    formats.foreach { format =>
      val value = record(element = format)
      assert(value.element == format)
      assert(value.maxElements == 64)
      assert(value.parameters == parameters)
    }
  }

  it should "strictly validate schema identity, capacity, and parameter order" in {
    assertThrows[IllegalArgumentException](record(schemaIdentity = "ScalarBlock"))
    assertThrows[IllegalArgumentException](record(element = null))
    assertThrows[IllegalArgumentException](record(maxElements = 0))
    assertThrows[IllegalArgumentException](
      record(bindings = parameters.reverse)
    )
    assertThrows[IllegalArgumentException](
      record(bindings = Vector(
        RecordParameterBinding("meaning", "first"),
        RecordParameterBinding("meaning", "second")
      ))
    )
  }

  it should "separate meaning, capacity, and scalar-conversion compatibility" in {
    assert(TypeCompatibility.payload(record(), record()) == TypeCompatibility.Direct)

    val numericConversion = TypeCompatibility.payload(
      record(element = ScalarFormat.UInt(16)),
      record(element = ScalarFormat.SInt(16))
    )
    assert(numericConversion.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(numericConversion.toString.contains("changes numeric representation"))

    val bitCast = TypeCompatibility.payload(
      record(element = ScalarFormat.UInt(16)),
      record(element = ScalarFormat.Opaque(16, "example.format.opaque-sample"))
    )
    assert(bitCast.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(bitCast.toString.contains("changes scalar meaning"))

    val capacity = TypeCompatibility.payload(
      record(maxElements = 64),
      record(maxElements = 128)
    )
    assert(capacity.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(capacity.toString.contains("scalar block-size adapter required"))

    val meaning = TypeCompatibility.payload(
      record(),
      record(bindings = Vector(
        RecordParameterBinding("bitmap-indexing", "msb-first-position"),
        RecordParameterBinding("distinguished-zero", "all-zero-stored-pattern")
      ))
    )
    assert(meaning.isInstanceOf[TypeCompatibility.Incompatible])
    assert(meaning.toString.contains("parameter mismatch"))

    val schema = TypeCompatibility.payload(
      record(),
      record(schemaIdentity = "example.record.other-block")
    )
    assert(schema.isInstanceOf[TypeCompatibility.Incompatible])
    assert(schema.toString.contains("schema mismatch"))

    val numericRecord = PayloadType.NumericBlockRecord(
      recordSchema,
      ScalarFormat.UInt(16),
      64,
      parameters
    )
    assert(TypeCompatibility.payload(
      record(element = ScalarFormat.UInt(16)),
      numericRecord
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "require schema 1.3 and the scalar-block capability" in {
    val current = contract()
    assert(current.schema.revision == ContractSchema.moduleContract.revision)
    assert(current.schema.capabilities.contains(
      ContractSchema.scalarBlockRecordsCapability
    ))
    assert(CategoryContractPolicy.validate(current).isEmpty)

    val schema12 = ContractSchema.moduleContract.copy(
      revision = SchemaRevision(1, 2),
      capabilities = ContractSchema.moduleContract.capabilities -
        ContractSchema.scalarBlockRecordsCapability
    )
    val missingCapability = ContractSchema.moduleContract.copy(
      capabilities = ContractSchema.moduleContract.capabilities -
        ContractSchema.scalarBlockRecordsCapability
    )
    assertThrows[IllegalArgumentException](contract(schema = schema12))
    assertThrows[IllegalArgumentException](contract(schema = missingCapability))

    val mislabeledNumeric = contract(category = ModuleCategory.QuantizationTransform)
    val issues = CategoryContractPolicy.validate(mislabeledNumeric)
    assert(issues.exists(_.code == "category-numeric-payload"))
  }

  it should "give elastic buffers exact and format-distinct payload identities" in {
    val binary16 = record(element = ScalarFormat.binary16)
    val bfloat16 = record(element = ScalarFormat.BFloat16)
    val binaryBuffer = ElasticBufferContracts.buffer(
      binary16,
      boundary = BoundarySemantics.Block
    )
    val bfloatBuffer = ElasticBufferContracts.buffer(
      bfloat16,
      boundary = BoundarySemantics.Block
    )

    assert(binaryBuffer.inputs.head.payload == binary16)
    assert(binaryBuffer.outputs.head.payload == binary16)
    assert(binaryBuffer.elaborationParameters != bfloatBuffer.elaborationParameters)
    assert(binaryBuffer.elaborationParameters.exists(
      binding => binding.name == "payload" &&
        binding.value.startsWith("hex-")
    ))
  }
}
