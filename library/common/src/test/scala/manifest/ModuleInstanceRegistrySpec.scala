/*
 * ReMoZ | manifest | ModuleInstanceRegistrySpec
 *
 * - Hold binary16 and binary32 instances under stable module identities.
 * - Connect matched transport instances.
 */

package modularhwcomp.manifest.registry

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{
  DeltaVarIntContracts,
  ScalarFormatTransportContracts,
  Signed64DyadicToBinary32RneContracts
}
import modularhwcomp.manifest.schema.{
  ElaborationParameterBinding,
  LegacyManifestProvenance
}
import org.scalatest.flatspec.AnyFlatSpec

class ModuleInstanceRegistrySpec extends AnyFlatSpec {
  behavior of "ModuleInstanceRegistry"

  private val binary16Parameters = ParameterSetIdentity.requireValid(
    "format=ieee-binary16,lanes=1"
  )
  private val binary32Parameters = ParameterSetIdentity.requireValid(
    "format=ieee-binary32,lanes=1"
  )

  private val serializer16 = ModuleInstanceIdentity.requireValid(
    "transport.binary16.serializer",
    ScalarFormatTransportContracts.serializerIdentity,
    binary16Parameters
  )
  private val parser16 = ModuleInstanceIdentity.requireValid(
    "transport.binary16.parser",
    ScalarFormatTransportContracts.parserIdentity,
    binary16Parameters
  )
  private val serializer32 = ModuleInstanceIdentity.requireValid(
    "transport.binary32.serializer",
    ScalarFormatTransportContracts.serializerIdentity,
    binary32Parameters
  )
  private val parser32 = ModuleInstanceIdentity.requireValid(
    "transport.binary32.parser",
    ScalarFormatTransportContracts.parserIdentity,
    binary32Parameters
  )

  private val transportEntries = Seq(
    ModuleInstanceEntry(
      serializer16,
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16)
    ),
    ModuleInstanceEntry(
      parser16,
      ScalarFormatTransportContracts.parser(ScalarFormat.binary16)
    ),
    ModuleInstanceEntry(
      serializer32,
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary32)
    ),
    ModuleInstanceEntry(
      parser32,
      ScalarFormatTransportContracts.parser(ScalarFormat.binary32)
    )
  )

  private def completeRegistry(): ModuleInstanceRegistry =
    ModuleInstanceRegistry.build(transportEntries).fold(
      issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )

  it should "hold binary16 and binary32 instances under stable module identities" in {
    val registry = completeRegistry()

    assert(registry.size == 4)
    assert(
      serializer16.module == serializer32.module,
      "width must not be embedded in the serializer ModuleIdentity"
    )
    assert(
      parser16.module == parser32.module,
      "width must not be embedded in the parser ModuleIdentity"
    )
    assert(serializer16.parameterSet != serializer32.parameterSet)
  }

  it should "connect matched transport instances" in {
    val registry = completeRegistry()

    assert(registry.connect(serializer16, "out", parser16, "in").isRight)
    assert(registry.connect(serializer32, "out", parser32, "in").isRight)
  }

  it should "reject cross-width transport edges" in {
    val registry = completeRegistry()
    val halfToSingle = registry.connect(serializer16, "out", parser32, "in")
    val singleToHalf = registry.connect(serializer32, "out", parser16, "in")

    assert(halfToSingle.isLeft)
    assert(singleToHalf.isLeft)
    assert(halfToSingle.left.toOption.exists(_.contains("encoded format mismatch")))
    assert(singleToHalf.left.toOption.exists(_.contains("encoded format mismatch")))
  }

  it should "reject duplicate design-local instance keys" in {
    val duplicate16 = ModuleInstanceIdentity.requireValid(
      "transport.serializer",
      ScalarFormatTransportContracts.serializerIdentity,
      binary16Parameters
    )
    val duplicate32 = ModuleInstanceIdentity.requireValid(
      "transport.serializer",
      ScalarFormatTransportContracts.serializerIdentity,
      binary32Parameters
    )
    val result = ModuleInstanceRegistry.build(Seq(
      ModuleInstanceEntry(
        duplicate16,
        ScalarFormatTransportContracts.serializer(ScalarFormat.binary16)
      ),
      ModuleInstanceEntry(
        duplicate32,
        ScalarFormatTransportContracts.serializer(ScalarFormat.binary32)
      )
    ))

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(_.code == "duplicate-instance-key")))
  }

  it should "reject unstable or noncanonical parameter-set identities" in {
    assert(ParameterSetIdentity.parse(
      "lanes=1,format=ieee-binary16"
    ).isLeft)
    assert(ParameterSetIdentity.parse(
      "format=IEEE-binary16,lanes=1"
    ).isLeft)
    assert(ParameterSetIdentity.parse(
      "format=latest,lanes=1"
    ).isLeft)
    assert(ParameterSetIdentity.parse(
      "format=ieee-binary16,version=v1"
    ).isLeft)
    assert(ParameterSetIdentity.parse(
      "format=ieee-binary16,format=ieee-binary32"
    ).isLeft)
  }

  it should "reject a binary16 contract mislabeled as binary32" in {
    val mislabeled = ModuleInstanceIdentity.requireValid(
      "transport.mislabeled.serializer",
      ScalarFormatTransportContracts.serializerIdentity,
      binary32Parameters
    )
    val result = ModuleInstanceRegistry.build(Seq(ModuleInstanceEntry(
      mislabeled,
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16)
    )))

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(
      _.code == "instance-parameter-set-mismatch"
    )))
  }

  it should "reject a 32-bit delta encoder mislabeled as 16-bit" in {
    val contract = DeltaVarIntContracts.deltaEncoder(32)
    val mislabeled = ModuleInstanceIdentity.requireValid(
      "delta.mislabeled.encoder",
      contract.identity,
      ParameterSetIdentity.requireValid("sample-bits=16")
    )
    val result = ModuleInstanceRegistry.build(Seq(
      ModuleInstanceEntry(mislabeled, contract)
    ))

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(issue =>
      issue.code == "instance-parameter-set-mismatch" &&
        issue.message.contains("sample-bits=32")
    )))
  }

  it should "represent parameterless native contracts without allowing labels" in {
    val contract = ScalarFormatTransportContracts
      .serializer(ScalarFormat.binary16)
      .copy(elaborationParameters = Vector.empty)
    val parameterless = ParameterSetIdentity.from(Map.empty).toOption.get
    val truthful = ModuleInstanceIdentity.requireForContract(
      "transport.parameterless.serializer",
      contract
    )
    val mislabeled = ModuleInstanceIdentity.requireValid(
      "transport.parameterless.mislabeled",
      contract.identity,
      binary16Parameters
    )

    assert(parameterless.value == "none")
    assert(parameterless.bindings.isEmpty)
    assert(ModuleInstanceRegistry.build(Seq(
      ModuleInstanceEntry(truthful, contract)
    )).isRight)
    val rejected = ModuleInstanceRegistry.build(Seq(
      ModuleInstanceEntry(mislabeled, contract)
    ))
    assert(rejected.left.toOption.exists(_.exists(issue =>
      issue.code == "instance-parameter-set-mismatch" &&
        issue.message.contains("requires 'none'")
    )))
    val legacy = contract.copy(
      legacy = Some(LegacyManifestProvenance("LegacySerializer", 1, None))
    )
    assert(ModuleInstanceIdentity.createForContract(
      "transport.legacy.serializer",
      legacy
    ).isLeft)
  }

  it should "apply the same stability grammar to contract bindings" in {
    assertThrows[IllegalArgumentException] {
      ElaborationParameterBinding("format", "latest")
    }
    assertThrows[IllegalArgumentException] {
      ElaborationParameterBinding("version", "one")
    }
    assert(ParameterSetIdentity.parse(
      "format=modularhwcomp.format.uleb128.uint-33,out-bytes=4"
    ).isRight)
  }

  it should "accept schema 1.7 instances and reject unknown required capabilities" in {
    val contract = Signed64DyadicToBinary32RneContracts.converter
    val identity = ModuleInstanceIdentity.requireForContract(
      "numeric.rne.converter",
      contract
    )
    assert(ModuleInstanceRegistry.build(Seq(
      ModuleInstanceEntry(identity, contract)
    )).isRight)

    val unsupported = contract.copy(schema = contract.schema.copy(
      capabilities = contract.schema.capabilities +
        "example.capability.unknown-numeric-semantics"
    ))
    val result = ModuleInstanceRegistry.build(Seq(
      ModuleInstanceEntry(identity, unsupported)
    ))
    assert(result.left.toOption.exists(_.exists(
      _.code == "unsupported-contract-schema"
    )))
  }
}
