/*
 * ReMoZ | manifest | ContractSchemaSpec
 *
 * - Use stable textual identities without embedding interface revisions.
 * - Keep schema revision checks separate from schema names.
 */

package modularhwcomp.manifest.schema

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{ImplementedModuleManifests, ScalarFormatTransportContracts}
import org.scalatest.flatspec.AnyFlatSpec

class ContractSchemaSpec extends AnyFlatSpec {
  behavior of "the contributor-facing contract schema"

  it should "use stable textual identities without embedding interface revisions" in {
    val parsed = ModuleIdentity.parse("modularhwcomp.generic.byte-packer")
    assert(parsed.isRight)
    assert(parsed.toOption.get.value == "modularhwcomp.generic.byte-packer")
    assert(ModuleIdentity.parse("BytePackerV2").isLeft)
    assert(ModuleIdentity.parse("modularhwcomp.generic.byte-packer-v2").isLeft)
    assert(ModuleIdentity.parse("modularhwcomp..byte-packer").isLeft)
  }

  it should "keep schema revision checks separate from schema names" in {
    val reader = SchemaDescriptor(
      "modularhwcomp.module-contract",
      SchemaRevision(1, 2),
      Set("modularhwcomp.capability.scalar-formats")
    )
    val supported = SchemaDescriptor(
      "modularhwcomp.module-contract",
      SchemaRevision(1, 1),
      Set("modularhwcomp.capability.scalar-formats")
    )
    val additive = supported.copy(revision = SchemaRevision(1, 3))
    val breaking = supported.copy(revision = SchemaRevision(2, 0))
    val unsupportedCapability = additive.copy(
      capabilities = additive.capabilities + "modularhwcomp.capability.future-feature"
    )

    assert(reader.accepts(supported) == Right(()))
    assert(reader.accepts(additive) == Right(()))
    assert(reader.accepts(unsupportedCapability).isLeft)
    assert(reader.accepts(breaking).isLeft)
  }

  it should "advertise elaboration bindings as an additive schema capability" in {
    val current = ContractSchema.moduleContract
    val capability = "modularhwcomp.capability.elaboration-parameters"
    val previousReader = current.copy(
      revision = SchemaRevision(1, 0),
      capabilities = current.capabilities -- Set(
        capability,
        ContractSchema.numericBlockRecordsCapability,
        ContractSchema.scalarBlockRecordsCapability,
        ContractSchema.numericOperationPoliciesCapability
      )
    )
    val elaborationDocument = previousReader.copy(
      revision = SchemaRevision(1, 1),
      capabilities = previousReader.capabilities + capability
    )

    assert(elaborationDocument.revision == SchemaRevision(1, 1))
    assert(current.capabilities.contains(capability))
    assert(previousReader.accepts(elaborationDocument).isLeft)
    assert(current.accepts(elaborationDocument) == Right(()))
  }

  it should "gate numeric block records as an additive schema 1.2 capability" in {
    val current = ContractSchema.moduleContract
    val capability = ContractSchema.numericBlockRecordsCapability
    val schema11Reader = current.copy(
      revision = SchemaRevision(1, 1),
      capabilities = current.capabilities - capability
    )

    assert(current.revision == SchemaRevision(1, 6))
    assert(current.capabilities.contains(capability))
    assert(schema11Reader.accepts(current).isLeft)
    assert(current.accepts(schema11Reader) == Right(()))
  }

  it should "gate scalar block records as an additive schema 1.3 capability" in {
    val current = ContractSchema.moduleContract
    val capability = ContractSchema.scalarBlockRecordsCapability
    val schema12Reader = current.copy(
      revision = SchemaRevision(1, 2),
      capabilities = current.capabilities - capability
    )

    assert(ContractSchema.scalarBlockRecordsRevision == SchemaRevision(1, 3))
    assert(current.revision == SchemaRevision(1, 6))
    assert(current.capabilities.contains(capability))
    assert(schema12Reader.accepts(current).isLeft)
    assert(current.accepts(schema12Reader) == Right(()))
  }

  it should "gate numeric operation policies as an additive schema 1.4 capability" in {
    val current = ContractSchema.moduleContract
    val capability = ContractSchema.numericOperationPoliciesCapability
    val schema13Reader = current.copy(
      revision = SchemaRevision(1, 3),
      capabilities = current.capabilities - capability
    )

    assert(ContractSchema.numericOperationPoliciesRevision == SchemaRevision(1, 4))
    assert(current.revision == SchemaRevision(1, 6))
    assert(current.capabilities.contains(capability))
    assert(schema13Reader.accepts(current).isLeft)
    assert(current.accepts(schema13Reader) == Right(()))
  }


  it should "gate applicability and rejection enforcement as schema 1.5" in {
    val current = ContractSchema.moduleContract
    val capability =
      ContractSchema.numericOperationPolicyApplicabilityCapability
    val schema14Reader = current.copy(
      revision = SchemaRevision(1, 4),
      capabilities = current.capabilities - capability
    )
    val fixedPredicate = NumericOperationPolicy(
      rounding = RoundingMode.Exact,
      nan = NaNPolicy.NotApplicable,
      infinity = InfinityPolicy.NotApplicable,
      subnormal = SubnormalPolicy.NotApplicable,
      signedZero = SignedZeroPolicy.NotApplicable,
      overflow = OverflowPolicy.NotApplicable,
      comparison = ComparisonPolicy.DecodedNumericOrder,
      intermediateFormat = ScalarFormat.Fixed(16, 8, signed = true),
      errorGuarantee = ErrorGuarantee.PredicateExact
    )
    val base = ScalarFormatTransportContracts.serializer(ScalarFormat.binary16)

    assert(
      ContractSchema.numericOperationPolicyApplicabilityRevision ==
        SchemaRevision(1, 5)
    )
    assert(current.revision == SchemaRevision(1, 6))
    assert(current.capabilities.contains(capability))
    assert(schema14Reader.accepts(current).isLeft)
    assert(current.accepts(schema14Reader) == Right(()))
    intercept[IllegalArgumentException] {
      base.copy(schema = schema14Reader.copy(
        capabilities = schema14Reader.capabilities + capability
      ))
    }
    intercept[IllegalArgumentException] {
      base.copy(
        schema = schema14Reader,
        numericOperationPolicy = Some(fixedPredicate)
      )
    }
    assert(
      base.copy(numericOperationPolicy = Some(fixedPredicate)).schema ==
        current
    )
  }

  it should "add scoped numeric semantics in schema 1.7 without upgrading 1.6 documents" in {
    val previous = ContractSchema.moduleContract
    val current = ContractSchema.moduleContract17
    val capability = ContractSchema.scopedNumericSemanticsCapability
    val correctlyRounded = NumericOperationPolicy(
      rounding = RoundingMode.NearestTiesEven,
      nan = NaNPolicy.NotApplicable,
      infinity = InfinityPolicy.NotApplicable,
      subnormal = SubnormalPolicy.PreserveGradual,
      signedZero = SignedZeroPolicy.ResultSignCanonicalExactZeroPositive,
      overflow = OverflowPolicy.ToInfinity,
      comparison = ComparisonPolicy.NotApplicable,
      intermediateFormat = ScalarFormat.SInt(64),
      errorGuarantee = ErrorGuarantee.CorrectlyRounded,
      correctlyRoundedDestination = Some(
        NumericFieldReference("out", "stored_bits")
      )
    )
    val base = ScalarFormatTransportContracts.serializer(ScalarFormat.binary16)

    assert(previous.revision == SchemaRevision(1, 6))
    assert(!previous.capabilities.contains(capability))
    assert(current.revision == SchemaRevision(1, 7))
    assert(current.capabilities.contains(capability))
    assert(current.accepts(previous) == Right(()))
    assert(previous.accepts(current).isLeft)
    intercept[IllegalArgumentException] {
      base.copy(numericOperationPolicy = Some(correctlyRounded))
    }
    assert(
      base.copy(
        schema = current,
        numericOperationPolicy = Some(correctlyRounded)
      ).schema == current
    )
  }

  it should "make datatype and byte-format adapters explicit" in {
    import PayloadType._
    import TypeCompatibility._

    assert(payload(
      Scalar(ScalarFormat.UInt(32)),
      Scalar(ScalarFormat.UInt(32))
    ) == Direct)
    assert(payload(
      Scalar(ScalarFormat.UInt(32)),
      Scalar(ScalarFormat.binary32)
    ).isInstanceOf[ExplicitAdapterRequired])
    assert(payload(
      Bytes(1, Some("format.example")),
      Bytes(4, Some("format.example"))
    ).isInstanceOf[ExplicitAdapterRequired])
    assert(payload(
      Bytes(1, Some("format.first")),
      Bytes(1, Some("format.second"))
    ).isInstanceOf[Incompatible])
  }

  it should "wrap current manifests without changing their domains or metadata" in {
    val packerManifest = ImplementedModuleManifests.bytePacker(4)
    val unpackerManifest = ImplementedModuleManifests.byteUnpacker(4)
    val packer = LegacyManifestBridge.wrap(
      packerManifest,
      ModuleIdentity.requireValid("modularhwcomp.generic.byte-packer"),
      ModuleCategory.InterfaceAdapter,
      InterfaceProfile.BeatTransform
    )
    val unpacker = LegacyManifestBridge.wrap(
      unpackerManifest,
      ModuleIdentity.requireValid("modularhwcomp.generic.byte-unpacker"),
      ModuleCategory.InterfaceAdapter,
      InterfaceProfile.BeatTransform
    )

    assert(packer.legacy.exists(_.name == "BytePacker"))
    assert(packer.legacy.exists(_.version == packerManifest.version))
    assert(packer.outputs.head.payload == PayloadType.Legacy(
      packerManifest.outputs.head.domain
    ))
    assert(TypeCompatibility.ports(
      packer.outputs.head,
      unpacker.inputs.head
    ) == TypeCompatibility.Direct)

    val statusSemantics = PortSemantics(
      PortRole.Status,
      TransferProtocol.ValidPulse,
      BoundarySemantics.Beat,
      OrderingSemantics.InOrder
    )
    val overridden = LegacyManifestBridge.wrap(
      packerManifest,
      ModuleIdentity.requireValid("modularhwcomp.generic.byte-packer-status"),
      ModuleCategory.InterfaceAdapter,
      InterfaceProfile.BeatTransform,
      portSemantics = Map((PortDirection.Output, "out") -> statusSemantics)
    )
    assert(overridden.outputs.head.semantics == statusSemantics)
  }
}
