/*
 * ReMoZ | manifest | PositiveBinary32ErrorBoundDecoderNativeContractsSpec
 *
 * - Publish the exact physical scalar and result-record types.
 * - Lock one-for-one ready-valid beat semantics and native policy.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{
  ModuleInstanceIdentity,
  ModuleRegistry,
  RegistryEntry
}
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.Binary32DyadicConstants
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the narrow native contract of the positive binary32 interpreter. */
class PositiveBinary32ErrorBoundDecoderNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native positive binary32 error-bound decoder contract"

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input in"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output out"))

  it should "publish the exact physical scalar and result-record types" in {
    val contract = PositiveBinary32ErrorBoundDecoderContracts.decoder
    val expectedInput = PayloadType.Scalar(
      ScalarFormat.binary32,
      lanes = 1,
      envelope = ScalarEnvelope.BareDecoupled
    )
    val expectedResult = PayloadType.NumericRecord(
      PositiveBinary32ErrorBoundDecoderContracts.resultSchema,
      Vector(
        NumericRecordField("is_valid", ScalarFormat.UInt(1)),
        NumericRecordField(
          "coefficient",
          ScalarFormat.SInt(Binary32DyadicConstants.CoefficientBits)
        ),
        NumericRecordField(
          "binary_exponent",
          ScalarFormat.SInt(Binary32DyadicConstants.ExponentBits)
        )
      )
    )

    assert(PositiveBinary32ErrorBoundDecoderContracts.inputPayload == expectedInput)
    assert(PositiveBinary32ErrorBoundDecoderContracts.resultPayload == expectedResult)
    assert(input(contract).payload == expectedInput)
    assert(output(contract).payload == expectedResult)

    val fields = output(contract).payload.asInstanceOf[PayloadType.NumericRecord]
      .fields
    assert(fields.map(_.name) ==
      Vector("is_valid", "coefficient", "binary_exponent"))
    assert(fields.map(_.format) == expectedResult.fields.map(_.format))
  }

  it should "lock one-for-one ready-valid beat semantics and native policy" in {
    val contract = PositiveBinary32ErrorBoundDecoderContracts.decoder
    val expectedSemantics = PortSemantics(
      role = PortRole.Data,
      transfer = TransferProtocol.ReadyValid,
      boundary = BoundarySemantics.Beat,
      ordering = OrderingSemantics.InOrder
    )

    assert(contract.schema.revision == SchemaRevision(1, 6))
    assert(contract.contractRevision == SchemaRevision(1, 0))
    assert(contract.identity == PositiveBinary32ErrorBoundDecoderContracts.identity)
    assert(contract.category == ModuleCategory.InterfaceAdapter)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.inputs.map(_.name) == Vector("in"))
    assert(contract.outputs.map(_.name) == Vector("out"))
    assert(input(contract).semantics == expectedSemantics)
    assert(output(contract).semantics == expectedSemantics)
    assert(contract.stateScope == StateScope.Stateless)
    assert(contract.stallBehavior == StallBehavior.FullyStallable)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.elaborationParameters.isEmpty)
    assert(contract.numericOperationPolicy.isEmpty)
    assert(contract.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)
  }

  it should "make the accepted domain and invalid-record zeros explicit" in {
    val contract = PositiveBinary32ErrorBoundDecoderContracts.decoder
    val inputDescription = input(contract).description.toLowerCase
    val outputDescription = output(contract).description.toLowerCase

    assert(inputDescription.contains("raw ieee binary32 stored word"))
    assert(inputDescription.contains("no default, inferred, or configured error bound"))
    Vector(
      "record is_valid is distinct from the ready/valid transfer signal",
      "positive finite nonzero binary32 normals and subnormals",
      "coefficient is positive and odd",
      "equals coefficient times two raised to binary_exponent exactly",
      "canonical zero",
      "does not perform floating arithmetic",
      "rounding",
      "quantization",
      "compression",
      "decompression",
      "compression-error guarantee"
    ).foreach { phrase =>
      assert(outputDescription.contains(phrase),
        phrase + ": " + outputDescription)
    }
  }

  it should "provide a deterministic parameterless factory without an inverse graph claim" in {
    val first = PositiveBinary32ErrorBoundDecoderContracts.decoder
    val second = PositiveBinary32ErrorBoundDecoderContracts.decoder
    val firstInstance = ModuleInstanceIdentity.requireForContract("first", first)
    val secondInstance = ModuleInstanceIdentity.requireForContract("second", second)

    assert(first == second)
    assert(firstInstance.parameterSet.value == "none")
    assert(secondInstance.parameterSet.value == "none")
    assert(firstInstance.parameterSet.bindings.isEmpty)
    assert(secondInstance.parameterSet.bindings.isEmpty)
    assert(firstInstance.module == secondInstance.module)
    assert(firstInstance != secondInstance)
    assert(first.inverse.isEmpty)
  }

  it should "require explicit adaptation from unlike binary and record meanings" in {
    val inputPayload = PositiveBinary32ErrorBoundDecoderContracts.inputPayload
    val resultPayload = PositiveBinary32ErrorBoundDecoderContracts.resultPayload

    assert(TypeCompatibility.payload(inputPayload, inputPayload) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(resultPayload, resultPayload) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(inputPayload, resultPayload)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(resultPayload, inputPayload)
      .isInstanceOf[TypeCompatibility.Incompatible])
  }
}
