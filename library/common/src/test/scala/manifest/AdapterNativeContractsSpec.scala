/*
 * ReMoZ | manifest | AdapterNativeContractsSpec
 *
 * - Preserve byte grammar across every tested pack/unpack width.
 * - Reject byte-width and byte-grammar mismatches.
 */

package modularhwcomp.manifest

import modularhwcomp.adapters.ScalarFormatLittleEndian
import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Table-driven checks for the first high-reuse native adapter contracts. */
class AdapterNativeContractsSpec extends AnyFlatSpec {
  behavior of "native adapter contracts"

  private def registry(
      forward: ModuleContract,
      inverse: ModuleContract
  ): ModuleRegistry = ModuleRegistry.build(Seq(
    RegistryEntry(forward),
    RegistryEntry(inverse)
  )).fold(
    issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
    identity
  )

  it should "preserve byte grammar across every tested pack/unpack width" in {
    val binary16Bytes = ScalarFormatLittleEndian.byteFormatIdentity(
      ScalarFormat.binary16
    )
    val cases = Seq(
      (1, None),
      (2, None),
      (4, Some(binary16Bytes)),
      (8, Some("example.format.application-frame"))
    )

    cases.foreach { case (width, formatIdentity) =>
      val packer = BytePackingContracts.packer(width, formatIdentity)
      val unpacker = BytePackingContracts.unpacker(width, formatIdentity)
      val catalog = registry(packer, unpacker)

      assert(packer.identity == BytePackingContracts.packerIdentity)
      assert(unpacker.identity == BytePackingContracts.unpackerIdentity)
      assert(packer.inputs.head.payload == PayloadType.Bytes(1, formatIdentity))
      assert(packer.outputs.head.payload == PayloadType.Bytes(width, formatIdentity))
      assert(unpacker.inputs.head.payload == PayloadType.Bytes(width, formatIdentity))
      assert(unpacker.outputs.head.payload == PayloadType.Bytes(1, formatIdentity))
      assert(packer.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(unpacker.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(packer.stateScope == StateScope.Frame)
      assert(unpacker.stateScope == StateScope.Beat)
      assert(packer.maxOutputPerInput.contains(1))
      assert(unpacker.maxOutputPerInput.contains(width))
      assert(CategoryContractPolicy.validate(packer).isEmpty)
      assert(CategoryContractPolicy.validate(unpacker).isEmpty)
      assert(catalog.connect(
        BytePackingContracts.packerIdentity,
        "out",
        BytePackingContracts.unpackerIdentity,
        "in"
      ).isRight)
    }
  }

  it should "reject byte-width and byte-grammar mismatches" in {
    val widthMismatch = registry(
      BytePackingContracts.packer(4),
      BytePackingContracts.unpacker(2)
    ).connect(
      BytePackingContracts.packerIdentity,
      "out",
      BytePackingContracts.unpackerIdentity,
      "in"
    )
    val formatMismatch = registry(
      BytePackingContracts.packer(4, Some("example.format.alpha")),
      BytePackingContracts.unpacker(4, Some("example.format.beta"))
    ).connect(
      BytePackingContracts.packerIdentity,
      "out",
      BytePackingContracts.unpackerIdentity,
      "in"
    )

    assert(widthMismatch.isLeft)
    assert(widthMismatch.left.toOption.exists(_.contains("byte-width adapter required")))
    assert(formatMismatch.isLeft)
    assert(formatMismatch.left.toOption.exists(_.contains("encoded format mismatch")))
  }

  it should "describe the complete commanded Int32 word-adapter IO" in {
    val cases = Seq(
      (1, 8),
      (64, 16),
      (4096, 16)
    )

    cases.foreach { case (maxItems, frameIdBits) =>
      val serializer = FixedInt32TransportContracts.serializer(maxItems, frameIdBits)
      val parser = FixedInt32TransportContracts.parser(maxItems, frameIdBits)
      val catalog = registry(serializer, parser)

      assert(serializer.identity == FixedInt32TransportContracts.serializerIdentity)
      assert(parser.identity == FixedInt32TransportContracts.parserIdentity)
      assert(serializer.ports.map(_.name) == Vector("cfg", "in", "out", "busy", "error"))
      assert(parser.ports.map(_.name) == Vector("cfg", "in", "out", "busy", "error"))
      assert(serializer.inputs.find(_.name == "in").exists(
        _.payload == PayloadType.Scalar(
          FixedInt32TransportContracts.bitPatternFormat,
          envelope = ScalarEnvelope.BareDecoupled
        )
      ))
      assert(serializer.outputs.find(_.name == "out").exists(
        _.payload == PayloadType.Bytes(
          1,
          Some(FixedInt32TransportContracts.byteFormatIdentity)
        )
      ))
      assert(parser.outputs.find(_.name == "out").exists(
        _.payload == PayloadType.Scalar(
          FixedInt32TransportContracts.bitPatternFormat,
          envelope = ScalarEnvelope.BareDecoupled
        )
      ))
      assert(serializer.outputs.find(_.name == "error").exists(
        _.semantics.transfer == TransferProtocol.ValidPulse
      ))
      assert(parser.outputs.find(_.name == "busy").exists(
        _.semantics.transfer == TransferProtocol.Combinational
      ))
      assert(CategoryContractPolicy.validate(serializer).isEmpty)
      assert(CategoryContractPolicy.validate(parser).isEmpty)
      assert(catalog.connect(
        FixedInt32TransportContracts.serializerIdentity,
        "out",
        FixedInt32TransportContracts.parserIdentity,
        "in"
      ).isRight)
    }
  }

  it should "describe the real scalar serializer/parser error-status outputs" in {
    Seq(
      ScalarFormat.binary16,
      ScalarFormat.binary32,
      ScalarFormat.SInt(64)
    ).foreach { format =>
      val contracts = Seq(
        ScalarFormatTransportContracts.serializer(format),
        ScalarFormatTransportContracts.parser(format)
      )
      contracts.foreach { contract =>
        val error = contract.outputs.find(_.name == "error").getOrElse(
          fail(s"${contract.identity} is missing its hardware error output")
        )
        assert(error.semantics.role == PortRole.Status)
        assert(error.semantics.transfer == TransferProtocol.ValidPulse)
        assert(error.semantics.boundary == BoundarySemantics.Frame)
        assert(error.payload == PayloadType.Record(
          "modularhwcomp.record.stream-status"
        ))
        assert(CategoryContractPolicy.validate(contract).isEmpty)
      }
    }
  }

  it should "keep Int32 patterns opaque and distinct from IEEE binary32" in {
    val scalarParser = ScalarFormatTransportContracts.parser(ScalarFormat.binary32)
    val fixedSerializer = FixedInt32TransportContracts.serializer(maxItems = 64)
    val mixedRegistry = ModuleRegistry.build(Seq(
      RegistryEntry(fixedSerializer.copy(inverse = None)),
      RegistryEntry(scalarParser.copy(inverse = None))
    )).fold(
      issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )

    val byteEdge = mixedRegistry.connect(
      FixedInt32TransportContracts.serializerIdentity,
      "out",
      ScalarFormatTransportContracts.parserIdentity,
      "in"
    )
    val scalarEdge = TypeCompatibility.payload(
      PayloadType.Scalar(FixedInt32TransportContracts.bitPatternFormat),
      PayloadType.Scalar(ScalarFormat.binary32)
    )

    assert(byteEdge.isLeft)
    assert(byteEdge.left.toOption.exists(_.contains("encoded format mismatch")))
    assert(!scalarEdge.directlyConnectable)
    assert(scalarEdge.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
  }
}
