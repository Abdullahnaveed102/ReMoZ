/*
 * ReMoZ | manifest | FloatingBlockStatisticsNativeContractsSpec
 *
 * - Publish all selected floating representations under one identity.
 * - Lock finite-domain, signed-zero, subnormal, and rejection policies.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the public floating SampleBlock -> compact min/max contract and graph. */
class FloatingBlockStatisticsNativeContractsSpec extends AnyFlatSpec {
  behavior of "native floating block statistics contracts"

  private val formats = Vector[ScalarFormat](
    ScalarFormat.binary16,
    ScalarFormat.BFloat16,
    ScalarFormat.binary32
  )

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail("missing input " + name))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail("missing output " + name))

  it should "publish all selected floating representations under one identity" in {
    formats.foreach { format =>
      val contract =
        FloatingBlockStatisticsContracts.sequentialMinMax(format, 128)
      assert(contract.identity ==
        FloatingBlockStatisticsContracts.minMaxIdentity)
      assert(contract.category == ModuleCategory.PredictionStatistics)
      assert(contract.interfaceProfile == InterfaceProfile.BlockTransform)
      assert(contract.stateScope == StateScope.Block)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.inverse.isEmpty)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(input(contract, "in").payload ==
        PayloadType.Block(format, 128))
      assert(output(contract, "out").payload ==
        FloatingBlockStatisticsContracts.minMaxSummary(format, 128))
      assert(output(contract, "error").semantics.role == PortRole.Status)
      assert(output(contract, "error").semantics.transfer ==
        TransferProtocol.ValidPulse)
      assert(contract.elaborationParameters.map(p => p.name -> p.value).toMap ==
        Map("format" -> format.canonicalName, "max-block-size" -> "128"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
  }

  it should "lock finite-domain, signed-zero, subnormal, and rejection policies" in {
    formats.foreach { format =>
      val contract =
        FloatingBlockStatisticsContracts.sequentialMinMax(format, 17)
      val record = output(contract, "out").payload
        .asInstanceOf[PayloadType.NumericBlockRecord]
      val parameters = record.parameters.map(p => p.name -> p.value).toMap
      assert(record.schemaIdentity ==
        "modularhwcomp.record.floating-exact-min-max-summary")
      assert(record.element == format)
      assert(record.maxElements == 17)
      assert(parameters("accepted-domain") ==
        "finite-including-subnormal-and-signed-zero")
      assert(parameters("inactive-sample-lanes") == "canonical-zero")
      assert(parameters("zero-tie-rule") ==
        "retain-first-encountered-stored-pattern")

      val policy = contract.numericOperationPolicy.get
      assert(policy.rounding == RoundingMode.Exact)
      assert(policy.nan == NaNPolicy.Reject)
      assert(policy.infinity == InfinityPolicy.Reject)
      assert(policy.subnormal == SubnormalPolicy.PreserveGradual)
      assert(policy.signedZero == SignedZeroPolicy.PreserveDistinct)
      assert(policy.overflow == OverflowPolicy.NotApplicable)
      assert(policy.comparison == ComparisonPolicy.IeeePartialOrder)
      assert(policy.intermediateFormat == format)
      assert(policy.errorGuarantee == ErrorGuarantee.ExactValue)
      assert(policy.rejectEnforcement.exists(
        _.statusOutput.contains("error")))
    }
  }

  it should "connect the generic block collector directly to the scanner" in {
    formats.foreach { format =>
      val graph = FloatingBlockStatisticsInstanceGraphs
        .collectorScan(format, 128)
        .fold(issues => fail(issues.mkString("; ")), identity)
      assert(graph.registry.identities.size == 2)
      assert(graph.edges.size == 1)
      val edge = graph.edges.head
      assert(edge.producer.instanceKey == "collector")
      assert(edge.outputName == "out")
      assert(edge.consumer.instanceKey == "min-max")
      assert(edge.inputName == "in")
      val entries = graph.registry.identities
        .flatMap(graph.registry.entry)
        .map(entry => entry.identity.instanceKey -> entry).toMap
      assert(TypeCompatibility.ports(
        output(entries("collector").contract, "out"),
        input(entries("min-max").contract, "in")
      ) == TypeCompatibility.Direct)
    }
  }

  it should "reject formats without implemented comparison layouts" in {
    Seq[ScalarFormat](
      ScalarFormat.UInt(32),
      ScalarFormat.SInt(32),
      ScalarFormat.binary64,
      ScalarFormat.Fixed(32, 16, signed = true)
    ).foreach { format =>
      assertThrows[IllegalArgumentException] {
        FloatingBlockStatisticsContracts.sequentialMinMax(format, 128)
      }
      assertThrows[IllegalArgumentException] {
        FloatingBlockStatisticsInstanceGraphs.collectorScan(format, 128)
      }
    }
    assertThrows[IllegalArgumentException] {
      FloatingBlockStatisticsContracts.sequentialMinMax(
        ScalarFormat.binary32, 0)
    }
    assertThrows[IllegalArgumentException] {
      FloatingBlockStatisticsContracts.sequentialMinMax(null, 128)
    }
  }
}
