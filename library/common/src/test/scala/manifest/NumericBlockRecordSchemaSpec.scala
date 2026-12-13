/*
 * ReMoZ | manifest | NumericBlockRecordSchemaSpec
 *
 * - Strictly validate identity, numeric type, capacity, and parameter order.
 * - Enforce exact meaning while delegating element conversion to scalar compatibility.
 */

package modularhwcomp.manifest.schema

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest._
import org.scalatest.flatspec.AnyFlatSpec

class NumericBlockRecordSchemaSpec extends AnyFlatSpec {
  behavior of "PayloadType.NumericBlockRecord"

  private val schema = "example.numeric.residual-block"
  private val parameters = Vector(
    RecordParameterBinding("layout", "row-major"),
    RecordParameterBinding("meaning", "prediction-residual")
  )

  private def record(
      element: ScalarFormat = ScalarFormat.SInt(16),
      maxElements: Int = 64,
      schemaIdentity: String = schema,
      bindings: Vector[RecordParameterBinding] = parameters
  ): PayloadType.NumericBlockRecord =
    PayloadType.NumericBlockRecord(
      schemaIdentity,
      element,
      maxElements,
      bindings
    )

  it should "strictly validate identity, numeric type, capacity, and parameter order" in {
    assertThrows[IllegalArgumentException](record(schemaIdentity = "ResidualBlock"))
    assertThrows[IllegalArgumentException](
      record(element = ScalarFormat.Opaque(16, "example.opaque-sample"))
    )
    assertThrows[IllegalArgumentException](record(maxElements = 0))
    assertThrows[IllegalArgumentException](
      record(
        bindings = Vector(
          RecordParameterBinding("meaning", "prediction-residual"),
          RecordParameterBinding("layout", "row-major")
        )
      )
    )
    assertThrows[IllegalArgumentException](
      record(
        bindings = Vector(
          RecordParameterBinding("meaning", "prediction-residual"),
          RecordParameterBinding("meaning", "quantization-index")
        )
      )
    )
  }

  it should "enforce exact meaning while delegating element conversion to scalar compatibility" in {
    assert(TypeCompatibility.payload(record(), record()) == TypeCompatibility.Direct)

    val signedConversion = TypeCompatibility.payload(
      record(element = ScalarFormat.UInt(16)),
      record(element = ScalarFormat.SInt(16))
    )
    assert(signedConversion.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(!signedConversion.directlyConnectable)

    val ieeeConversion = TypeCompatibility.payload(
      record(element = ScalarFormat.UInt(32)),
      record(element = ScalarFormat.binary32)
    )
    assert(ieeeConversion.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(!ieeeConversion.directlyConnectable)

    val capacityMismatch = TypeCompatibility.payload(
      record(maxElements = 64),
      record(maxElements = 128)
    )
    assert(capacityMismatch.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])

    val meaningMismatch = TypeCompatibility.payload(
      record(),
      record(
        bindings = Vector(
          RecordParameterBinding("layout", "row-major"),
          RecordParameterBinding("meaning", "quantization-index")
        )
      )
    )
    assert(meaningMismatch.isInstanceOf[TypeCompatibility.Incompatible])

    val schemaMismatch = TypeCompatibility.payload(
      record(),
      record(schemaIdentity = "example.numeric.quantization-block")
    )
    assert(schemaMismatch.isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "require schema 1.2 capability on a numeric block transform" in {
    val semantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Block,
      OrderingSemantics.InOrder
    )
    val contract = ModuleContract(
      identity = ModuleIdentity.requireValid("example.numeric.block-transform"),
      displayName = "Numeric block transform",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          record(),
          semantics,
          "Numeric block input"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          record(),
          semantics,
          "Numeric block output"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive
    )

    assert(CategoryContractPolicy.validate(contract).isEmpty)
    val schema11 = contract.schema.copy(revision = SchemaRevision(1, 1))
    val missingCapability = contract.schema.copy(
      capabilities = contract.schema.capabilities -
        ContractSchema.numericBlockRecordsCapability
    )
    assertThrows[IllegalArgumentException](contract.copy(schema = schema11))
    assertThrows[IllegalArgumentException](
      contract.copy(schema = missingCapability)
    )
  }
}
