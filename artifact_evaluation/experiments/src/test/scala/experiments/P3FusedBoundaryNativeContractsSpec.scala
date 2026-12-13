/*
 * ReMoZ | experiments | P3FusedBoundaryNativeContractsSpec
 *
 * - Replace two direct standard edges with matched direct edges.
 * - Reject an implicit datatype change at the fused input.
 */

package modularhwcomp.experiments

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.{
  BlockOrchestrationContracts,
  ExactBlockBitPackingContracts,
  ReuseScope
}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Freezes the matched standardized and fused P3B semantic boundaries. */
class P3FusedBoundaryNativeContractsSpec extends AnyFlatSpec {
  behavior of "P3 fused collector/min-max boundary"

  private val UInt16 = ScalarFormat.UInt(16)

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output"))

  it should "replace two direct standard edges with matched direct edges" in {
    val scheduler = BlockOrchestrationContracts.scheduler(UInt16, 64)
    val collector = BlockOrchestrationContracts.collector(UInt16, 64)
    val minimum =
      ExactBlockBitPackingContracts.sequentialBlockMinMax(UInt16, 64)
    val detector =
      ExactBlockBitPackingContracts.bitWidthDetector(UInt16, 64)
    val fused =
      P3FusedBoundaryContracts.fusedBlockMinMaxCollector(UInt16, 64)

    assert(TypeCompatibility.ports(output(scheduler), input(collector)) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(output(collector), input(minimum)) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(output(scheduler), input(fused)) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(output(minimum), input(detector)) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(output(fused), input(detector)) ==
      TypeCompatibility.Direct)
    assert(output(fused).payload == output(minimum).payload)
    assert(output(fused).semantics == output(minimum).semantics)
  }

  it should "reject an implicit datatype change at the fused input" in {
    val UInt32 = ScalarFormat.UInt(32)
    val producer = BlockOrchestrationContracts.scheduler(UInt32, 64)
    val fused =
      P3FusedBoundaryContracts.fusedBlockMinMaxCollector(UInt16, 64)
    val compatibility = TypeCompatibility.ports(output(producer), input(fused))
    assert(!compatibility.directlyConnectable)
    assert(compatibility.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
  }

  it should "remain an experiment-only policy-valid contract" in {
    val fused =
      P3FusedBoundaryContracts.fusedBlockMinMaxCollector(UInt16, 64)
    assert(fused.reuseScope == ReuseScope.FamilyCore("p3-experiment"))
    assert(CategoryContractPolicy.validate(fused).isEmpty)
  }
}
