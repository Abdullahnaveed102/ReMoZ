/*
 * ReMoZ | manifest | FloatingStoredPatternClassifierNativeContractsSpec
 *
 * - Lock the exact physical record schema, field order, and formats.
 * - Cover all supported formats with stable canonical parameters.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.FloatingStoredPatternClassifier
import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleInstanceIdentity, ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the exact native record boundary of the floating-pattern classifier. */
class FloatingStoredPatternClassifierNativeContractsSpec extends AnyFlatSpec {
  behavior of "native floating stored-pattern classifier contract"

  private val supported = Vector[ScalarFormat](
    ScalarFormat.binary16,
    ScalarFormat.BFloat16,
    ScalarFormat.binary32
  )

  private val fieldNames = Vector(
    "stored_bits",
    "sign",
    "is_zero",
    "is_subnormal",
    "is_normal",
    "is_infinity",
    "is_quiet_nan",
    "is_signaling_nan"
  )

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input in"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output out"))

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  it should "lock the exact physical record schema, field order, and formats" in {
    supported.foreach { format =>
      val contract = FloatingStoredPatternClassifierContracts.classifier(format)
      val expectedInput = PayloadType.Scalar(
        format,
        lanes = 1,
        envelope = ScalarEnvelope.BareDecoupled
      )
      val expectedFields = Vector(
        NumericRecordField("stored_bits", format),
        NumericRecordField("sign", ScalarFormat.UInt(1)),
        NumericRecordField("is_zero", ScalarFormat.UInt(1)),
        NumericRecordField("is_subnormal", ScalarFormat.UInt(1)),
        NumericRecordField("is_normal", ScalarFormat.UInt(1)),
        NumericRecordField("is_infinity", ScalarFormat.UInt(1)),
        NumericRecordField("is_quiet_nan", ScalarFormat.UInt(1)),
        NumericRecordField("is_signaling_nan", ScalarFormat.UInt(1))
      )
      val expectedOutput = PayloadType.NumericRecord(
        FloatingStoredPatternClassifierContracts.classificationSchema,
        expectedFields
      )

      assert(input(contract).payload == expectedInput)
      assert(output(contract).payload == expectedOutput)
      assert(FloatingStoredPatternClassifierContracts
        .classificationPayload(format) == expectedOutput)

      val record = output(contract).payload.asInstanceOf[PayloadType.NumericRecord]
      assert(record.schemaIdentity ==
        "modularhwcomp.record.floating-stored-pattern-classification")
      assert(record.fields.map(_.name) == fieldNames)
      assert(record.fields.map(_.format) == expectedFields.map(_.format))
    }
  }

  it should "cover all supported formats with stable canonical parameters" in {
    supported.foreach { format =>
      val selected =
        FloatingStoredPatternClassifier.requireParameters(format)
      val first =
        FloatingStoredPatternClassifierContracts.classifier(format)
      val second =
        FloatingStoredPatternClassifierContracts.classifier(format)
      val firstInstance = ModuleInstanceIdentity.requireForContract(
        "first", first)
      val secondInstance = ModuleInstanceIdentity.requireForContract(
        "second", second)

      assert(selected.sourceFormat == format)
      assert(first == second)
      assert(parameters(first) == Map("format" -> format.canonicalName))
      assert(first.elaborationParameters ==
        ElaborationParameterBinding.canonical(
          "format" -> format.canonicalName))
      assert(firstInstance.parameterSet == secondInstance.parameterSet)
    }

    val binary16 = ModuleInstanceIdentity.requireForContract(
      "binary16",
      FloatingStoredPatternClassifierContracts.classifier(
        ScalarFormat.binary16)
    )
    val bfloat16 = ModuleInstanceIdentity.requireForContract(
      "bfloat16",
      FloatingStoredPatternClassifierContracts.classifier(
        ScalarFormat.BFloat16)
    )
    assert(binary16.parameterSet != bfloat16.parameterSet)
  }

  it should "lock the adapter category, beat protocol, and exact policy boundary" in {
    val beatData = PortSemantics(
      role = PortRole.Data,
      transfer = TransferProtocol.ReadyValid,
      boundary = BoundarySemantics.Beat,
      ordering = OrderingSemantics.InOrder
    )

    supported.foreach { format =>
      val contract =
        FloatingStoredPatternClassifierContracts.classifier(format)

      assert(contract.identity.value ==
        "modularhwcomp.generic.adapter.floating-stored-pattern-classifier")
      assert(contract.contractRevision == SchemaRevision(1, 0))
      assert(contract.inputs.map(_.name) == Vector("in"))
      assert(contract.outputs.map(_.name) == Vector("out"))
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
      assert(contract.stateScope == StateScope.Stateless)
      assert(contract.stallBehavior == StallBehavior.FullyStallable)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.inverse.isEmpty)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.numericOperationPolicy.isEmpty)
      assert(contract.legacy.isEmpty)
      assert(input(contract).semantics == beatData)
      assert(output(contract).semantics == beatData)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        contract.identity.toString + ": " +
          CategoryContractPolicy.validate(contract).mkString(", "))
      assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)
    }
  }

  it should "state classification semantics without inventing numeric behavior" in {
    supported.foreach { format =>
      val contract =
        FloatingStoredPatternClassifierContracts.classifier(format)
      val inputDescription = input(contract).description.toLowerCase
      val outputDescription = output(contract).description.toLowerCase

      assert(inputDescription.contains("raw stored-bit pattern"))
      assert(inputDescription.contains("preserved unchanged"))
      Vector(
        "stored_bits field preserves",
        "raw input bits exactly",
        "six mutually exclusive and exhaustive magnitude-class flags",
        "zero",
        "subnormal",
        "normal",
        "infinity",
        "quiet-nan",
        "signaling-nan",
        "sign is orthogonal",
        "quiet bit is the most-significant bit of the fraction",
        "producer-qualified by out.valid",
        "no floating-point arithmetic",
        "comparison",
        "ordering",
        "canonicalization",
        "lossy-compression claim"
      ).foreach { term =>
        assert(outputDescription.contains(term),
          term + ": " + outputDescription)
      }
    }
  }

  it should "keep equal-width binary16 and bfloat16 records incompatible" in {
    val binary16 = FloatingStoredPatternClassifierContracts
      .classificationPayload(ScalarFormat.binary16)
    val bfloat16 = FloatingStoredPatternClassifierContracts
      .classificationPayload(ScalarFormat.BFloat16)

    assert(TypeCompatibility.payload(binary16, binary16) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(bfloat16, bfloat16) ==
      TypeCompatibility.Direct)

    Vector(
      TypeCompatibility.payload(binary16, bfloat16),
      TypeCompatibility.payload(bfloat16, binary16)
    ).foreach { result =>
      assert(!result.directlyConnectable)
      assert(result.isInstanceOf[TypeCompatibility.Incompatible])
      assert(result.toString.contains("numeric record field mismatch"))
    }
  }

  it should "reject null and every unsupported scalar format" in {
    val invalid = Vector[ScalarFormat](
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.binary64,
      ScalarFormat.IeeeBinary(6, 9),
      ScalarFormat.Fixed(16, 8, signed = true),
      ScalarFormat.Opaque(16, "example.floating-pattern")
    )

    invalid.foreach { format =>
      intercept[IllegalArgumentException] {
        FloatingStoredPatternClassifier.requireParameters(format)
      }
      intercept[IllegalArgumentException] {
        FloatingStoredPatternClassifierContracts.classificationPayload(format)
      }
      intercept[IllegalArgumentException] {
        FloatingStoredPatternClassifierContracts.classifier(format)
      }
    }

    intercept[IllegalArgumentException] {
      FloatingStoredPatternClassifier.requireParameters(null)
    }
    intercept[IllegalArgumentException] {
      FloatingStoredPatternClassifierContracts.classificationPayload(null)
    }
    intercept[IllegalArgumentException] {
      FloatingStoredPatternClassifierContracts.classifier(null)
    }
  }
}
