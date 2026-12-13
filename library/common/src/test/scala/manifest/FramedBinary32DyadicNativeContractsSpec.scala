/*
 * ReMoZ | manifest | FramedBinary32DyadicNativeContractsSpec
 *
 * - Publish one exact lane-aware canonical dyadic record.
 * - Attach exact-value semantics without claiming rounding or fallback.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Machine-readable closure for the reciprocal binary32 canonical-dyadic pair. */
class FramedBinary32DyadicNativeContractsSpec extends AnyFlatSpec {
  behavior of "native framed binary32 dyadic contracts"

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input in"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output out"))

  private def requireGraph(
      value: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = value.fold(
    issues => fail(issues.map(item => item.code + ": " + item.message).mkString("; ")),
    identity
  )

  it should "publish one exact lane-aware canonical dyadic record" in {
    Seq(1, 2, 4, 7).foreach { lanes =>
      val domain = FramedBinary32DyadicContracts.domainRecord(lanes)
      val dyadic = FramedBinary32DyadicContracts.dyadicRecord(lanes)
      assert(domain == FramedFloatingDomainBoundaryContracts.splitRecord(
        ScalarFormat.binary32, lanes))
      assert(dyadic.schemaIdentity ==
        "modularhwcomp.record.framed-binary32-canonical-dyadic-domain")
      assert(dyadic.lanes == lanes)
      assert(dyadic.laneFields == Vector(
        NumericRecordField("coefficient", ScalarFormat.SInt(25)),
        NumericRecordField("binary_exponent", ScalarFormat.SInt(9)),
        NumericRecordField("bypass_bits", ScalarFormat.binary32),
        NumericRecordField("bypass", ScalarFormat.UInt(1))
      ))
      assert(dyadic.frameFields.isEmpty)
      assert(dyadic.parameters.map(item => item.name -> item.value).toMap == Map(
        "bypass-pattern-domain" ->
          "all-non-finite-normal-binary32-stored-patterns",
        "dyadic-normal-form" ->
          "nonzero-odd-signed-coefficient-times-power-of-two",
        "finite-normal-pattern-domain" -> "ieee-binary32-finite-normal"
      ))
      assert(dyadic.parameters.map(_.name) == dyadic.parameters.map(_.name).sorted)
    }
  }

  it should "attach exact-value semantics without claiming rounding or fallback" in {
    val encoder = FramedBinary32DyadicContracts.encoder(lanes = 4)
    val decoder = FramedBinary32DyadicContracts.decoder(lanes = 4)
    val policy = FramedBinary32DyadicContracts.exactValuePolicy

    assert(encoder.schema.revision == SchemaRevision(1, 6))
    assert(encoder.schema.capabilities.contains(
      ContractSchema.framedNumericRecordsCapability))
    assert(encoder.schema.capabilities.contains(
      ContractSchema.numericExactValueGuaranteeCapability))
    assert(policy.rounding == RoundingMode.Exact)
    assert(policy.nan == NaNPolicy.PreservePayload)
    assert(policy.infinity == InfinityPolicy.Preserve)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.signedZero == SignedZeroPolicy.PreserveDistinct)
    assert(policy.overflow == OverflowPolicy.NotApplicable)
    assert(policy.comparison == ComparisonPolicy.NotApplicable)
    assert(policy.intermediateFormat == ScalarFormat.SInt(25))
    assert(policy.errorGuarantee == ErrorGuarantee.ExactValue)
    assert(policy.errorBoundSource.isEmpty)
    assert(policy.rejectEnforcement.isEmpty)

    Vector(encoder, decoder).foreach { contract =>
      assert(contract.contractRevision == SchemaRevision(1, 0))
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Stateless)
      assert(contract.stallBehavior == StallBehavior.FullyStallable)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.numericOperationPolicy.contains(policy))
      assert(contract.legacy.isEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString(", "))
    }
    assert(encoder.inverse.contains(decoder.identity))
    assert(decoder.inverse.contains(encoder.identity))
    assert(input(encoder).payload != input(decoder).payload)
    assert(output(encoder).payload == input(decoder).payload)
    assert(output(decoder).payload == input(encoder).payload)

    val encoderDescription = output(encoder).description.toLowerCase
    val decoderDescription = output(decoder).description.toLowerCase
    assert(encoderDescription.contains("unique exact value"))
    assert(encoderDescription.contains("no block scaling"))
    assert(encoderDescription.contains("no") &&
      encoderDescription.contains("rounding"))
    assert(decoderDescription.contains("never rounds arbitrary dyadics"))
    assert(decoderDescription.contains("raw fallback"))
  }

  it should "make lane adaptation explicit and reject unrelated record meanings" in {
    val four = FramedBinary32DyadicContracts.dyadicRecord(lanes = 4)
    val two = FramedBinary32DyadicContracts.dyadicRecord(lanes = 2)
    val domain = FramedBinary32DyadicContracts.domainRecord(lanes = 4)

    assert(TypeCompatibility.payload(four, four) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(four, two)
      .isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(TypeCompatibility.payload(domain, four)
      .isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "register the reciprocal pair and build both direct native graphs" in {
    Seq(1, 4).foreach { lanes =>
      val encoder = FramedBinary32DyadicContracts.encoder(lanes)
      val decoder = FramedBinary32DyadicContracts.decoder(lanes)
      assert(ModuleRegistry.build(Vector(
        RegistryEntry(encoder), RegistryEntry(decoder))).isRight)
      val missing = ModuleRegistry.build(Vector(RegistryEntry(encoder)))
      assert(missing.isLeft)
      assert(missing.left.toOption.get.exists(_.code == "missing-inverse"))

      val domain = requireGraph(
        FramedBinary32DyadicInstanceGraphs.domainRoundTrip(lanes))
      assert(domain.identity ==
        FramedBinary32DyadicInstanceGraphs.domainRoundTripIdentity)
      assert(domain.nodeCount == 2 && domain.edgeCount == 1)
      assert(domain.isFullyNative)
      assert(domain.edges.map(edge =>
        edge.producer.instanceKey + "." + edge.outputName + "->" +
          edge.consumer.instanceKey + "." + edge.inputName
      ) == Vector("encoder.out->decoder.in"))

      val stored = requireGraph(
        FramedBinary32DyadicInstanceGraphs.storedRoundTrip(lanes))
      assert(stored.identity ==
        FramedBinary32DyadicInstanceGraphs.storedRoundTripIdentity)
      assert(stored.nodeCount == 4 && stored.edgeCount == 3)
      assert(stored.isFullyNative)
      assert(stored.edges.map(edge =>
        edge.producer.instanceKey + "." + edge.outputName + "->" +
          edge.consumer.instanceKey + "." + edge.inputName
      ) == Vector(
        "splitter.out->encoder.in",
        "encoder.out->decoder.in",
        "decoder.out->joiner.in"
      ))
    }
  }

  it should "reject nonpositive lane counts consistently" in {
    Seq(0, -1).foreach { lanes =>
      assertThrows[IllegalArgumentException] {
        FramedBinary32DyadicContracts.domainRecord(lanes)
      }
      assertThrows[IllegalArgumentException] {
        FramedBinary32DyadicContracts.dyadicRecord(lanes)
      }
      assertThrows[IllegalArgumentException] {
        FramedBinary32DyadicContracts.encoder(lanes)
      }
      assertThrows[IllegalArgumentException] {
        FramedBinary32DyadicContracts.decoder(lanes)
      }
      assertThrows[IllegalArgumentException] {
        FramedBinary32DyadicInstanceGraphs.domainRoundTrip(lanes)
      }
      assertThrows[IllegalArgumentException] {
        FramedBinary32DyadicInstanceGraphs.storedRoundTrip(lanes)
      }
    }
  }
}
