/*
 * ReMoZ | manifest | FramedBinary32BlockScaledInt64NativeContractsSpec
 *
 * - Publish one scalar-stream exact scaled record and explicit decision.
 * - Declare exact-value semantics with explicit status rejection.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Machine-readable closure for the exact checked signed-64 block pair. */
class FramedBinary32BlockScaledInt64NativeContractsSpec extends AnyFlatSpec {
  behavior of "native framed binary32 signed-64 block-scale contracts"

  private def requireGraph(
      value: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = value.fold(
    issues => fail(issues.map(item =>
      item.code + ": " + item.message).mkString("; ")),
    identity
  )

  it should "publish one scalar-stream exact scaled record and explicit decision" in {
    Seq(1, 8, 64).foreach { maxBlockSize =>
      val scaled =
        FramedBinary32BlockScaledInt64Contracts.scaledRecord(maxBlockSize)
      val decision =
        FramedBinary32BlockScaledInt64Contracts.decision(maxBlockSize)
      val blockTag =
        FramedBinary32BlockScaledInt64Contracts.blockTag(maxBlockSize)
      assert(scaled.schemaIdentity ==
        "modularhwcomp.record.framed-binary32-scaled-int64-domain")
      assert(scaled.lanes == 1)
      assert(scaled.laneFields == Vector(
        NumericRecordField("scaled_value", ScalarFormat.SInt(64)),
        NumericRecordField("bypass_bits", ScalarFormat.binary32),
        NumericRecordField("bypass", ScalarFormat.UInt(1))
      ))
      assert(scaled.frameFields.isEmpty)
      assert(scaled.parameters.map(_.name) ==
        scaled.parameters.map(_.name).sorted)
      assert(decision.schemaIdentity ==
        "modularhwcomp.record.binary32-block-scale-decision")
      assert(blockTag.schemaIdentity == "modularhwcomp.record.block-tag")
      assert(decision.parameters.map(item => item.name -> item.value).toMap
        .apply("raw-owner") == "parent-pipeline")
      assert(decision.parameters.map(item => item.name -> item.value).toMap
        .apply("full-block-tag-on-every-outcome") == "required")
    }
  }

  it should "declare exact-value semantics with explicit status rejection" in {
    val scaler = FramedBinary32BlockScaledInt64Contracts.scaler(64)
    val unscaler = FramedBinary32BlockScaledInt64Contracts.unscaler(64)
    val policy =
      FramedBinary32BlockScaledInt64Contracts.exactCheckedPolicy

    assert(scaler.schema.revision == SchemaRevision(1, 6))
    assert(policy.rounding == RoundingMode.Exact)
    assert(policy.nan == NaNPolicy.PreservePayload)
    assert(policy.infinity == InfinityPolicy.Preserve)
    assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
    assert(policy.signedZero == SignedZeroPolicy.PreserveDistinct)
    assert(policy.overflow == OverflowPolicy.Reject)
    assert(policy.comparison == ComparisonPolicy.NotApplicable)
    assert(policy.intermediateFormat == ScalarFormat.SInt(64))
    assert(policy.errorGuarantee == ErrorGuarantee.ExactValue)
    assert(policy.errorBoundSource.isEmpty)
    assert(policy.rejectEnforcement.contains(RejectEnforcement(
      statusOutput = Some("decision"))))

    Vector(scaler, unscaler).foreach { contract =>
      assert(contract.contractRevision == SchemaRevision(1, 0))
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.interfaceProfile == InterfaceProfile.BlockTransform)
      assert(contract.stateScope == StateScope.Block)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.numericOperationPolicy.contains(policy))
      assert(contract.legacy.isEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString(", "))
      assert(contract.outputs.exists(port =>
        port.name == "decision" && port.semantics.role == PortRole.Status))
    }
    assert(scaler.inverse.contains(unscaler.identity))
    assert(unscaler.inverse.contains(scaler.identity))
    assert(scaler.outputs.find(_.name == "decision").map(_.payload) ==
      unscaler.inputs.find(_.name == "descriptor").map(_.payload))
    assert(scaler.outputs.find(_.name == "out").map(_.payload) ==
      unscaler.inputs.find(_.name == "in").map(_.payload))
    assert(scaler.inputs.find(_.name == "cfg").exists(port =>
      port.payload == FramedBinary32BlockScaledInt64Contracts.blockTag(64) &&
        port.semantics.role == PortRole.Configuration))
    assert(scaler.outputs.find(_.name == "decision").get.description
      .contains("parent retains and selects matching raw"))
    assert(scaler.outputs.find(_.name == "decision").get.description
      .contains("complete cfg tag is retained"))
  }

  it should "build a fully native two-edge reciprocal graph" in {
    Seq(1, 64).foreach { maxBlockSize =>
      val scaler =
        FramedBinary32BlockScaledInt64Contracts.scaler(maxBlockSize)
      val unscaler =
        FramedBinary32BlockScaledInt64Contracts.unscaler(maxBlockSize)
      assert(ModuleRegistry.build(Vector(
        RegistryEntry(scaler), RegistryEntry(unscaler))).isRight)

      val graph = requireGraph(
        FramedBinary32BlockScaledInt64InstanceGraphs.roundTrip(maxBlockSize))
      assert(graph.identity ==
        FramedBinary32BlockScaledInt64InstanceGraphs.roundTripIdentity)
      assert(graph.nodeCount == 2)
      assert(graph.edgeCount == 2)
      assert(graph.isFullyNative)
      assert(graph.edges.map(edge =>
        edge.producer.instanceKey + "." + edge.outputName + "->" +
          edge.consumer.instanceKey + "." + edge.inputName
      ) == Vector(
        "scaler.decision->unscaler.descriptor",
        "scaler.out->unscaler.in"
      ))
    }
  }

  it should "make block-capacity mismatch incompatible and reject bad capacities" in {
    val source = FramedBinary32BlockScaledInt64Contracts.scaler(64)
      .outputs.find(_.name == "out").get.payload
    val sink = FramedBinary32BlockScaledInt64Contracts.unscaler(32)
      .inputs.find(_.name == "in").get.payload
    assert(TypeCompatibility.payload(source, sink)
      .isInstanceOf[TypeCompatibility.Incompatible])

    Seq(0, -1, 4097).foreach { maxBlockSize =>
      assertThrows[IllegalArgumentException] {
        FramedBinary32BlockScaledInt64Contracts.scaler(maxBlockSize)
      }
      assertThrows[IllegalArgumentException] {
        FramedBinary32BlockScaledInt64Contracts.unscaler(maxBlockSize)
      }
      assertThrows[IllegalArgumentException] {
        FramedBinary32BlockScaledInt64InstanceGraphs.roundTrip(maxBlockSize)
      }
    }
  }
}
