/*
 * ReMoZ | manifest | ContractPhysicalShapeSpec
 *
 * - Preserve the framed default but reject bare-to-framed scalar wiring.
 * - Mark fixed words bare and scalar-format transport framed.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.ScalarFormatLittleEndian
import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Regression for physical envelopes and parameterized record shapes. */
class ContractPhysicalShapeSpec extends AnyFlatSpec {
  behavior of "native contract physical shapes"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name")
    )

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name")
    )

  it should "preserve the framed default but reject bare-to-framed scalar wiring" in {
    val defaultEnvelope = PayloadType.Scalar(ScalarFormat.UInt(16))
    val bare = PayloadType.Scalar(
      ScalarFormat.UInt(16),
      envelope = ScalarEnvelope.BareDecoupled
    )
    val framed = PayloadType.Scalar(
      ScalarFormat.UInt(16),
      envelope = ScalarEnvelope.FramedSampleBeat
    )

    assert(defaultEnvelope == framed)
    val compatibility = TypeCompatibility.payload(bare, framed)
    assert(compatibility.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(compatibility.toString.contains("scalar-envelope adapter required"))
  }

  it should "mark fixed words bare and scalar-format transport framed" in {
    val fixedSerializer = FixedInt32TransportContracts.serializer(64, 16)
    val fixedParser = FixedInt32TransportContracts.parser(64, 16)
    val scalarSerializer = ScalarFormatTransportContracts.serializer(
      ScalarFormat.binary32
    )
    val scalarParser = ScalarFormatTransportContracts.parser(ScalarFormat.binary32)

    assert(input(fixedSerializer, "in").payload == PayloadType.Scalar(
      FixedInt32TransportContracts.bitPatternFormat,
      envelope = ScalarEnvelope.BareDecoupled
    ))
    assert(output(fixedParser, "out").payload == PayloadType.Scalar(
      FixedInt32TransportContracts.bitPatternFormat,
      envelope = ScalarEnvelope.BareDecoupled
    ))
    assert(input(scalarSerializer, "in").payload == PayloadType.Scalar(
      ScalarFormat.binary32,
      envelope = ScalarEnvelope.FramedSampleBeat
    ))
    assert(output(scalarParser, "out").payload == PayloadType.Scalar(
      ScalarFormat.binary32,
      envelope = ScalarEnvelope.FramedSampleBeat
    ))
  }

  it should "reject FixedInt32 configuration-record parameter mismatches" in {
    val cfg64x16 = input(
      FixedInt32TransportContracts.serializer(64, 16),
      "cfg"
    ).payload
    val cfg64x8 = input(
      FixedInt32TransportContracts.parser(64, 8),
      "cfg"
    ).payload
    val cfg32x16 = input(
      FixedInt32TransportContracts.parser(32, 16),
      "cfg"
    ).payload

    assert(TypeCompatibility.payload(cfg64x16, cfg64x16) == TypeCompatibility.Direct)
    Seq(cfg64x8, cfg32x16).foreach { mismatched =>
      val result = TypeCompatibility.payload(cfg64x16, mismatched)
      assert(result.isInstanceOf[TypeCompatibility.Incompatible])
      assert(result.toString.contains("record parameter mismatch"))
    }
  }

  it should "require canonical unique sorted record parameters" in {
    val schema = "example.record.parameterized"
    assertThrows[IllegalArgumentException] {
      PayloadType.Record(schema, Vector(
        RecordParameterBinding("max-items", "64"),
        RecordParameterBinding("frame-id-bits", "16")
      ))
    }
    assertThrows[IllegalArgumentException] {
      PayloadType.Record(schema, Vector(
        RecordParameterBinding("max-items", "32"),
        RecordParameterBinding("max-items", "64")
      ))
    }
  }

  it should "retain exact per-direction error semantics and state scopes" in {
    val scalarSerializer = ScalarFormatTransportContracts.serializer(
      ScalarFormat.binary16
    )
    val scalarParser = ScalarFormatTransportContracts.parser(ScalarFormat.binary16)
    val fixedSerializer = FixedInt32TransportContracts.serializer(64)
    val fixedParser = FixedInt32TransportContracts.parser(64)

    assert(BytePackingContracts.packer(4).stateScope == StateScope.Frame)
    assert(BytePackingContracts.unpacker(4).stateScope == StateScope.Beat)
    assert(output(scalarSerializer, "error").description.contains("nSamples"))
    assert(output(scalarParser, "error").description.contains("nBytes"))
    assert(output(scalarParser, "error").description.contains("partial-sample"))
    assert(output(fixedSerializer, "error").description.contains(
      "unsupported item-count"
    ))
    assert(!output(fixedSerializer, "error").description.contains("malformed"))
    assert(output(fixedParser, "error").description.contains("malformed byte-frame"))
  }

  it should "type and connect exact bfloat16 transport separately from binary16" in {
    val serializer = ScalarFormatTransportContracts.serializer(ScalarFormat.BFloat16)
    val parser = ScalarFormatTransportContracts.parser(ScalarFormat.BFloat16)
    val registry = ModuleRegistry.build(Seq(
      RegistryEntry(serializer),
      RegistryEntry(parser)
    )).fold(
      issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )

    assert(ScalarFormatLittleEndian.byteFormatIdentity(ScalarFormat.BFloat16) ==
      "modularhwcomp.format.scalar-little-endian.bfloat16")
    assert(input(serializer, "in").payload == PayloadType.Scalar(
      ScalarFormat.BFloat16,
      envelope = ScalarEnvelope.FramedSampleBeat
    ))
    assert(CategoryContractPolicy.validate(serializer).isEmpty)
    assert(CategoryContractPolicy.validate(parser).isEmpty)
    assert(registry.connect(
      ScalarFormatTransportContracts.serializerIdentity,
      "out",
      ScalarFormatTransportContracts.parserIdentity,
      "in"
    ).isRight)
    assert(
      ScalarFormatLittleEndian.byteFormatIdentity(ScalarFormat.BFloat16) !=
        ScalarFormatLittleEndian.byteFormatIdentity(ScalarFormat.binary16)
    )
  }
}
