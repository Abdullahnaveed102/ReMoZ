/*
 * ReMoZ | manifest | IntegerArithmeticNativeContractsSpec
 *
 * - Match every physical asymmetric-divider field exactly.
 * - Declare the real reservation, error, and numeric-transform semantics.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import modularhwcomp.quantization.{
  AsymmetricUnsignedDivisionRequest,
  AsymmetricUnsignedDivisionResult,
  UnsignedDivisionRequest,
  UnsignedDivisionResult
}
import org.scalatest.flatspec.AnyFlatSpec

/** Contract regression for the integer-only asymmetric divider boundary. */
class IntegerArithmeticNativeContractsSpec extends AnyFlatSpec {
  behavior of "native integer arithmetic contracts"

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing divider input"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing divider output"))

  it should "match every physical asymmetric-divider field exactly" in {
    val cases = Seq(
      (64, 32, 1),
      (64, 32, 2),
      (32, 16, 4),
      (18, 17, 3)
    )

    cases.foreach { case (dividendBits, divisorBits, bitsPerCycle) =>
      val contract = IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(
        dividendBits,
        divisorBits,
        bitsPerCycle
      )
      val rtlRequest = new AsymmetricUnsignedDivisionRequest(dividendBits, divisorBits)
      val rtlResult = new AsymmetricUnsignedDivisionResult(dividendBits, divisorBits)

      assert(contract.ports.map(_.name) == Vector("in", "out", "error"))
      assert(rtlRequest.elements.keySet == Set("dividend", "divisor"))
      assert(rtlRequest.dividend.getWidth == dividendBits)
      assert(rtlRequest.divisor.getWidth == divisorBits)
      assert(rtlResult.elements.keySet == Set("quotient", "remainder"))
      assert(rtlResult.quotient.getWidth == dividendBits)
      assert(rtlResult.remainder.getWidth == divisorBits)

      assert(input(contract).payload == PayloadType.NumericRecord(
        IntegerArithmeticContracts.asymmetricUnsignedDivisionRequestSchema,
        Vector(
          NumericRecordField("dividend", ScalarFormat.UInt(dividendBits)),
          NumericRecordField("divisor", ScalarFormat.UInt(divisorBits))
        )
      ))
      assert(output(contract).payload == PayloadType.NumericRecord(
        IntegerArithmeticContracts.asymmetricUnsignedDivisionResultSchema,
        Vector(
          NumericRecordField("quotient", ScalarFormat.UInt(dividendBits)),
          NumericRecordField("remainder", ScalarFormat.UInt(divisorBits))
        )
      ))
    }
  }

  it should "declare the real reservation, error, and numeric-transform semantics" in {
    val contract = IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider()
    val error = contract.outputs.find(_.name == "error").getOrElse(
      fail("missing divide-by-zero status output")
    )

    assert(contract.identity ==
      IntegerArithmeticContracts.asymmetricUnsignedDividerIdentity)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(input(contract).semantics.transfer == TransferProtocol.ReadyValid)
    assert(output(contract).semantics.transfer == TransferProtocol.ReadyValid)
    assert(error.payload == PayloadType.Record("modularhwcomp.record.stream-status"))
    assert(error.semantics.role == PortRole.Status)
    assert(error.semantics.transfer == TransferProtocol.ValidPulse)
    assert(error.description.contains("divide-by-zero"))
    assert(CategoryContractPolicy.validate(contract).isEmpty)
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)
  }

  it should "connect only identical unsigned-integer request shapes" in {
    val request64x32 = IntegerArithmeticContracts.asymmetricUnsignedDivisionRequest(64, 32)
    val request32x16 = IntegerArithmeticContracts.asymmetricUnsignedDivisionRequest(32, 16)
    val result64x32 = IntegerArithmeticContracts.asymmetricUnsignedDivisionResult(64, 32)
    val floatingRequest = PayloadType.NumericRecord(
      IntegerArithmeticContracts.asymmetricUnsignedDivisionRequestSchema,
      Vector(
        NumericRecordField("dividend", ScalarFormat.binary32),
        NumericRecordField("divisor", ScalarFormat.binary16)
      )
    )
    val signedRequest = PayloadType.NumericRecord(
      IntegerArithmeticContracts.asymmetricUnsignedDivisionRequestSchema,
      Vector(
        NumericRecordField("dividend", ScalarFormat.SInt(64)),
        NumericRecordField("divisor", ScalarFormat.SInt(32))
      )
    )

    assert(TypeCompatibility.payload(request64x32, request64x32) ==
      TypeCompatibility.Direct)
    Seq(request32x16, floatingRequest, signedRequest).foreach { incompatible =>
      val result = TypeCompatibility.payload(request64x32, incompatible)
      assert(result.isInstanceOf[TypeCompatibility.Incompatible])
      assert(result.toString.contains("numeric record field mismatch"))
    }
    assert(TypeCompatibility.payload(request64x32, result64x32)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      request64x32,
      PayloadType.Scalar(ScalarFormat.UInt(64))
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "mirror every RTL elaboration constraint" in {
    Seq(
      (2, 2, 1),
      (4, 2, 2),
      (6, 2, 3),
      (6, 3, 3)
    ).foreach { case (dividendBits, divisorBits, bitsPerCycle) =>
      assert(IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(
        dividendBits,
        divisorBits,
        bitsPerCycle
      ).ports.map(_.name) == Vector("in", "out", "error"))
    }

    assertThrows[IllegalArgumentException] {
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(16, 32, 1)
    }
    assertThrows[IllegalArgumentException] {
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(64, 1, 1)
    }
    assertThrows[IllegalArgumentException] {
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(65, 32, 1)
    }
    assertThrows[IllegalArgumentException] {
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(64, 32, 0)
    }
    assertThrows[IllegalArgumentException] {
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(64, 32, 3)
    }
    assertThrows[IllegalArgumentException] {
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(2, 2, 2)
    }
    assertThrows[IllegalArgumentException] {
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(3, 2, 3)
    }
    assertThrows[IllegalArgumentException] {
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(3, 3, 3)
    }
    assertThrows[IllegalArgumentException] {
      IntegerArithmeticContracts.asymmetricUnsignedDivisionRequest(16, 32)
    }
    assertThrows[IllegalArgumentException] {
      IntegerArithmeticContracts.asymmetricUnsignedDivisionResult(65, 32)
    }
    assertThrows[IllegalArgumentException] {
      NumericRecordField(
        "bits",
        ScalarFormat.Opaque(32, "example.scalar.opaque")
      )
    }
    assertThrows[IllegalArgumentException] {
      PayloadType.NumericRecord(
        "example.record.duplicate-fields",
        Vector(
          NumericRecordField("value", ScalarFormat.UInt(8)),
          NumericRecordField("value", ScalarFormat.UInt(8))
        )
      )
    }
  }

  it should "match every physical symmetric-divider field and shared schema" in {
    Seq(2, 32, 64).foreach { width =>
      val contract =
        IntegerArithmeticContracts.iterativeUnsignedDivider(width)
      val rtlRequest = new UnsignedDivisionRequest(width)
      val rtlResult = new UnsignedDivisionResult(width)
      val expectedRequest =
        IntegerArithmeticContracts.asymmetricUnsignedDivisionRequest(
          width,
          width
        )
      val expectedResult =
        IntegerArithmeticContracts.asymmetricUnsignedDivisionResult(
          width,
          width
        )

      assert(contract.ports.map(_.name) == Vector("in", "out", "error"))
      assert(rtlRequest.elements.keySet == Set("dividend", "divisor"))
      assert(rtlRequest.dividend.getWidth == width)
      assert(rtlRequest.divisor.getWidth == width)
      assert(rtlResult.elements.keySet == Set("quotient", "remainder"))
      assert(rtlResult.quotient.getWidth == width)
      assert(rtlResult.remainder.getWidth == width)
      assert(IntegerArithmeticContracts.unsignedDivisionRequest(width) ==
        expectedRequest)
      assert(IntegerArithmeticContracts.unsignedDivisionResult(width) ==
        expectedResult)
      assert(input(contract).payload == expectedRequest)
      assert(output(contract).payload == expectedResult)
      assert(contract.elaborationParameters.map(binding =>
        binding.name -> binding.value).toMap == Map(
        "width" -> width.toString
      ))
    }
  }

  it should "declare the exact symmetric reservation timing and error policy" in {
    val contract = IntegerArithmeticContracts.iterativeUnsignedDivider()
    val error = contract.outputs.find(_.name == "error").getOrElse(
      fail("missing symmetric divide-by-zero status output")
    )
    val inputDescription = input(contract).description
    val outputDescription = output(contract).description

    assert(contract.identity ==
      IntegerArithmeticContracts.unsignedDividerIdentity)
    assert(contract.identity !=
      IntegerArithmeticContracts.asymmetricUnsignedDividerIdentity)
    assert(contract.category == ModuleCategory.QuantizationTransform)
    assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.legacy.isEmpty)

    Seq(input(contract), output(contract)).foreach { port =>
      assert(port.semantics.role == PortRole.Data)
      assert(port.semantics.transfer == TransferProtocol.ReadyValid)
      assert(port.semantics.boundary == BoundarySemantics.Beat)
      assert(port.semantics.ordering == OrderingSemantics.InOrder)
    }
    assert(error.payload ==
      PayloadType.Record("modularhwcomp.record.stream-status"))
    assert(error.semantics.role == PortRole.Status)
    assert(error.semantics.transfer == TransferProtocol.ValidPulse)
    assert(error.semantics.boundary == BoundarySemantics.Beat)

    assert(inputDescription.contains("nonzero divisor"))
    assert(inputDescription.contains("without output stalls"))
    assert(inputDescription.contains("width + 2 = 34 clocks"))
    assert(inputDescription.contains("no same-cycle"))
    assert(outputDescription.contains("exact unsigned 32-bit quotient"))
    assert(outputDescription.contains("remainder"))
    assert(outputDescription.contains("stable under arbitrary output stalls"))
    assert(outputDescription.contains("cannot accept a replacement request"))
    assert(error.description.contains("next-cycle unbackpressured"))
    assert(error.description.contains("ProtocolViolation"))
    assert(error.description.contains("no result is produced"))
    assert(error.description.contains(
      "clean request may be accepted during the error pulse"))

    assert(CategoryContractPolicy.validate(contract).isEmpty)
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)
  }

  it should "directly share only equal-width unsigned asymmetric shapes" in {
    val symmetric = IntegerArithmeticContracts.iterativeUnsignedDivider(32)
    val asymmetric =
      IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(32, 32, 1)
    val request32 = input(symmetric).payload
    val result32 = output(symmetric).payload
    val request16 =
      IntegerArithmeticContracts.unsignedDivisionRequest(16)
    val floatingRequest = PayloadType.NumericRecord(
      IntegerArithmeticContracts.asymmetricUnsignedDivisionRequestSchema,
      Vector(
        NumericRecordField("dividend", ScalarFormat.binary32),
        NumericRecordField("divisor", ScalarFormat.binary32)
      )
    )
    val signedRequest = PayloadType.NumericRecord(
      IntegerArithmeticContracts.asymmetricUnsignedDivisionRequestSchema,
      Vector(
        NumericRecordField("dividend", ScalarFormat.SInt(32)),
        NumericRecordField("divisor", ScalarFormat.SInt(32))
      )
    )

    assert(request32 == input(asymmetric).payload)
    assert(result32 == output(asymmetric).payload)
    assert(TypeCompatibility.payload(
      request32, input(asymmetric).payload) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      result32, output(asymmetric).payload) == TypeCompatibility.Direct)

    Seq(request16, floatingRequest, signedRequest).foreach { other =>
      val compatibility = TypeCompatibility.payload(request32, other)
      assert(compatibility.isInstanceOf[TypeCompatibility.Incompatible])
      assert(compatibility.toString.contains(
        "numeric record field mismatch"))
    }
    assert(TypeCompatibility.payload(request32, result32)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      request32,
      PayloadType.Scalar(ScalarFormat.UInt(32))
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "reject unsupported symmetric widths without graph or inverse claims" in {
    Seq(2, 3, 32, 64).foreach { width =>
      val contract =
        IntegerArithmeticContracts.iterativeUnsignedDivider(width)
      assert(contract.elaborationParameters.map(binding =>
        binding.name -> binding.value) == Vector("width" -> width.toString))
      assert(contract.inverse.isEmpty)
      assert(contract.identity.value.startsWith("modularhwcomp.generic."))
      assert(!contract.identity.value.contains("composition"))
    }

    Seq(1, 65).foreach { width =>
      assertThrows[IllegalArgumentException] {
        IntegerArithmeticContracts.iterativeUnsignedDivider(width)
      }
      assertThrows[IllegalArgumentException] {
        IntegerArithmeticContracts.unsignedDivisionRequest(width)
      }
      assertThrows[IllegalArgumentException] {
        IntegerArithmeticContracts.unsignedDivisionResult(width)
      }
    }
  }
}
