/*
 * ReMoZ | manifest | ScalarFormatTransportContractsSpec
 *
 * - Connect matching binary16 and binary32 transport boundaries.
 * - Reject binary16 bytes at a binary32 parser.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema.{PayloadType, TypeCompatibility}
import org.scalatest.flatspec.AnyFlatSpec

class ScalarFormatTransportContractsSpec extends AnyFlatSpec {
  behavior of "ScalarFormatTransportContracts"

  private def registryFor(format: ScalarFormat): ModuleRegistry =
    ModuleRegistry.build(Seq(
      RegistryEntry(ScalarFormatTransportContracts.serializer(format)),
      RegistryEntry(ScalarFormatTransportContracts.parser(format))
    )).fold(
      issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )

  it should "connect matching binary16 and binary32 transport boundaries" in {
    Seq(ScalarFormat.binary16, ScalarFormat.binary32).foreach { format =>
      val registry = registryFor(format)
      assert(registry.connect(
        ScalarFormatTransportContracts.serializerIdentity,
        "out",
        ScalarFormatTransportContracts.parserIdentity,
        "in"
      ).isRight)
    }
  }

  it should "reject binary16 bytes at a binary32 parser" in {
    val registry = ModuleRegistry.build(Seq(
      RegistryEntry(ScalarFormatTransportContracts.serializer(ScalarFormat.binary16)),
      RegistryEntry(ScalarFormatTransportContracts.parser(ScalarFormat.binary32))
    )).fold(
      issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )

    val result = registry.connect(
      ScalarFormatTransportContracts.serializerIdentity,
      "out",
      ScalarFormatTransportContracts.parserIdentity,
      "in"
    )
    assert(result.isLeft)
    assert(result.left.toOption.exists(_.contains("encoded format mismatch")))
  }

  it should "require numeric conversion between UInt32 and IEEE binary32" in {
    val compatibility = TypeCompatibility.payload(
      PayloadType.Scalar(ScalarFormat.UInt(32)),
      PayloadType.Scalar(ScalarFormat.binary32)
    )

    assert(!compatibility.directlyConnectable)
    assert(compatibility.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
  }

  it should "give each IEEE width a distinct exact byte grammar" in {
    val binary16Bytes = ScalarFormatTransportContracts
      .serializer(ScalarFormat.binary16)
      .outputs.head.payload
    val binary32Bytes = ScalarFormatTransportContracts
      .serializer(ScalarFormat.binary32)
      .outputs.head.payload

    assert(binary16Bytes != binary32Bytes)
  }
}
