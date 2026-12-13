/*
 * ReMoZ | manifest | FramedFloatingDomainBoundaryNativeContractsSpec
 *
 * - Encode the format, lanes, and lane-preserving split semantics in the payload.
 * - Lock exact stateless framed behavior and reciprocal identities.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Locks the machine-readable boundary around the framed floating-domain pair.
  * Datapath tests prove the bit-level split/join behavior; this suite proves
  * that composition cannot silently change the format, lane count, framing,
  * or the intentionally narrow representation-only scope of the primitive.
  */
class FramedFloatingDomainBoundaryNativeContractsSpec extends AnyFlatSpec {
  behavior of "native framed floating-domain boundary contracts"

  private val supported = Vector[ScalarFormat](
    ScalarFormat.binary16,
    ScalarFormat.BFloat16,
    ScalarFormat.binary32
  )

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input in"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output out"))

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(item => item.name -> item.value).toMap

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      issue.code + ": " + issue.message).mkString("; ")),
    identity
  )

  it should "encode the format, lanes, and lane-preserving split semantics in the payload" in {
    supported.foreach { format =>
      Seq(1, 2, 4, 7).foreach { lanes =>
        val splitter =
          FramedFloatingDomainBoundaryContracts.splitter(format, lanes)
        val joiner =
          FramedFloatingDomainBoundaryContracts.joiner(format, lanes)
        val record =
          FramedFloatingDomainBoundaryContracts.splitRecord(format, lanes)
        val bindings = record.parameters.map(item => item.name -> item.value).toMap

        assert(input(splitter).payload == PayloadType.Scalar(
          format, lanes, ScalarEnvelope.FramedSampleBeat))
        assert(output(splitter).payload == record)
        assert(input(joiner).payload == record)
        assert(output(joiner).payload == input(splitter).payload)
        assert(record.schemaIdentity ==
          "modularhwcomp.record.framed-floating-domain-split")
        assert(record.lanes == lanes)
        assert(record.laneFields == Vector(
          NumericRecordField("finite_normal_bits", format),
          NumericRecordField("bypass_bits", format),
          NumericRecordField("bypass", ScalarFormat.UInt(1))
        ))
        assert(record.frameFields.isEmpty)
        assert(bindings == Map(
          "bypass-pattern-domain" -> "all-non-finite-normal-stored-patterns",
          "finite-normal-pattern-domain" -> "finite-normal-stored-patterns"
        ))
        assert(record.parameters.map(_.name) == record.parameters.map(_.name).sorted)
        assert(parameters(splitter) == Map(
          "format" -> format.canonicalName,
          "lanes" -> lanes.toString
        ))
        assert(parameters(joiner) == parameters(splitter))
      }
    }
  }

  it should "lock exact stateless framed behavior and reciprocal identities" in {
    val frameData = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )

    supported.foreach { format =>
      val splitter =
        FramedFloatingDomainBoundaryContracts.splitter(format, lanes = 4)
      val joiner =
        FramedFloatingDomainBoundaryContracts.joiner(format, lanes = 4)

      assert(splitter.identity ==
        FramedFloatingDomainBoundaryContracts.splitterIdentity)
      assert(joiner.identity ==
        FramedFloatingDomainBoundaryContracts.joinerIdentity)
      assert(splitter.inverse.contains(joiner.identity))
      assert(joiner.inverse.contains(splitter.identity))

      Vector(splitter, joiner).foreach { contract =>
        assert(contract.contractRevision == SchemaRevision(1, 1))
        assert(contract.category == ModuleCategory.InterfaceAdapter)
        assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
        assert(contract.stateScope == StateScope.Stateless)
        assert(contract.stallBehavior == StallBehavior.FullyStallable)
        assert(contract.correctness == CorrectnessClass.Exact)
        assert(contract.maxOutputPerInput.contains(1))
        assert(contract.reuseScope == ReuseScope.GenericPrimitive)
        assert(contract.numericOperationPolicy.isEmpty)
        assert(contract.legacy.isEmpty)
        assert(input(contract).semantics == frameData)
        assert(output(contract).semantics == frameData)
        assert(CategoryContractPolicy.validate(contract).isEmpty,
          contract.identity.toString + ": " +
            CategoryContractPolicy.validate(contract).mkString(", "))
      }
    }
  }

  it should "state exact partitioning while excluding compact-side-path and policy claims" in {
    val splitter = FramedFloatingDomainBoundaryContracts.splitter(
      ScalarFormat.binary32, lanes = 4)
    val joiner = FramedFloatingDomainBoundaryContracts.joiner(
      ScalarFormat.binary32, lanes = 4)
    val splitterIn = input(splitter).description.toLowerCase
    val splitterOut = output(splitter).description.toLowerCase
    val joinerIn = input(joiner).description.toLowerCase
    val joinerOut = output(joiner).description.toLowerCase

    assert(splitterIn.contains("contiguous low-index prefix"))
    assert(splitterIn.contains("canonical zero"))
    Vector(splitterOut, joinerIn, joinerOut).foreach { description =>
      assert(description.contains("lane"))
    }
    assert(splitterOut.contains("signed zeros"))
    assert(splitterOut.contains("subnormals"))
    assert(splitterOut.contains("infinities"))
    assert(splitterOut.contains("nan sign/payload"))
    assert(splitterOut.contains("beat order plus lane index preserves source position"))
    assert(joinerOut.contains("direct splitter-to-joiner"))
    assert(joinerOut.contains("bit exact"))

    Vector(splitterOut, joinerOut).foreach { description =>
      Vector(
        "no arithmetic",
        "rounding",
        "canonicalization",
        "compaction",
        "capacity decision",
        "fallback"
      ).foreach(term => assert(description.contains(term), term + ": " + description))
    }
  }

  it should "keep format and lane identities incompatible even at equal bit widths" in {
    val binary16 = FramedFloatingDomainBoundaryContracts
      .splitRecord(ScalarFormat.binary16, lanes = 4)
    val bfloat16 = FramedFloatingDomainBoundaryContracts
      .splitRecord(ScalarFormat.BFloat16, lanes = 4)
    val binary16TwoLane = FramedFloatingDomainBoundaryContracts
      .splitRecord(ScalarFormat.binary16, lanes = 2)

    assert(TypeCompatibility.payload(binary16, binary16) == TypeCompatibility.Direct)

    val formatMismatch = TypeCompatibility.payload(binary16, bfloat16)
    assert(!formatMismatch.directlyConnectable)
    assert(formatMismatch.isInstanceOf[TypeCompatibility.Incompatible])
    assert(formatMismatch.toString.contains("record field mismatch"))

    val laneMismatch = TypeCompatibility.payload(binary16, binary16TwoLane)
    assert(!laneMismatch.directlyConnectable)
    assert(laneMismatch.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(laneMismatch.toString.contains("lane adapter required"))
  }

  it should "register only the complete reciprocal pair and build its direct graph" in {
    supported.foreach { format =>
      Seq(1, 4).foreach { lanes =>
        val splitter =
          FramedFloatingDomainBoundaryContracts.splitter(format, lanes)
        val joiner =
          FramedFloatingDomainBoundaryContracts.joiner(format, lanes)
        assert(ModuleRegistry.build(Seq(
          RegistryEntry(splitter), RegistryEntry(joiner))).isRight)

        val missing = ModuleRegistry.build(Seq(RegistryEntry(splitter)))
        assert(missing.isLeft)
        assert(missing.left.toOption.get.exists(_.code == "missing-inverse"))

        val graph = requireGraph(
          FramedFloatingDomainBoundaryInstanceGraphs.roundTrip(format, lanes))
        assert(graph.identity ==
          FramedFloatingDomainBoundaryInstanceGraphs.roundTripIdentity)
        assert(graph.nodeCount == 2)
        assert(graph.edgeCount == 1)
        assert(graph.nativeNodeCount == 2)
        assert(graph.legacyNodeCount == 0)
        assert(graph.isFullyNative)
        assert(graph.edges.map(edge =>
          edge.producer.instanceKey + "." + edge.outputName + "->" +
            edge.consumer.instanceKey + "." + edge.inputName
        ) == Vector("splitter.out->joiner.in"))
      }
    }
  }

  it should "reject nulls, unsupported formats, and nonpositive lane counts" in {
    val invalid = Vector[ScalarFormat](
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.binary64,
      ScalarFormat.IeeeBinary(6, 9),
      ScalarFormat.Fixed(16, 8, signed = true)
    )

    invalid.foreach { format =>
      intercept[IllegalArgumentException] {
        FramedFloatingDomainBoundaryContracts.splitter(format, lanes = 1)
      }
      intercept[IllegalArgumentException] {
        FramedFloatingDomainBoundaryContracts.joiner(format, lanes = 1)
      }
      intercept[IllegalArgumentException] {
        FramedFloatingDomainBoundaryInstanceGraphs.roundTrip(format, lanes = 1)
      }
    }
    supported.foreach { format =>
      Seq(0, -1).foreach { lanes =>
        intercept[IllegalArgumentException] {
          FramedFloatingDomainBoundaryContracts.splitRecord(format, lanes)
        }
        intercept[IllegalArgumentException] {
          FramedFloatingDomainBoundaryContracts.splitter(format, lanes)
        }
        intercept[IllegalArgumentException] {
          FramedFloatingDomainBoundaryContracts.joiner(format, lanes)
        }
      }
    }
    intercept[IllegalArgumentException] {
      FramedFloatingDomainBoundaryContracts.splitter(null, lanes = 1)
    }
    intercept[IllegalArgumentException] {
      FramedFloatingDomainBoundaryContracts.joiner(null, lanes = 1)
    }
  }
}
