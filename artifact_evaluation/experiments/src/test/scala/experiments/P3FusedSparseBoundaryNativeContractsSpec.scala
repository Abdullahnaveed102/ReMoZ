/*
 * ReMoZ | experiments | P3FusedSparseBoundaryNativeContractsSpec
 *
 * - Replace collector and splitter with matched direct edges.
 * - Reject an implicit datatype change at its input.
 */

package modularhwcomp.experiments

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.{
  BlockOrchestrationContracts,
  ReuseScope,
  SparseMapNativeContracts,
  ZeroBitmapContracts
}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Freezes the standard and fused P3C sparse-map semantic boundaries. */
class P3FusedSparseBoundaryNativeContractsSpec extends AnyFlatSpec {
  behavior of "P3 fused sparse-map boundary"

  private val UInt16 = ScalarFormat.UInt(16)

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output"))

  it should "replace collector and splitter with matched direct edges" in {
    val scheduler = BlockOrchestrationContracts.scheduler(UInt16, 64)
    val collector = BlockOrchestrationContracts.collector(UInt16, 64)
    val splitter = ZeroBitmapContracts.splitter(UInt16, 64)
    val serializer = SparseMapNativeContracts.blockSerializer(UInt16, 64)
    val fused = P3FusedSparseBoundaryContracts
      .fusedSparseMapBlockCollector(UInt16, 64)

    assert(TypeCompatibility.ports(output(scheduler), input(collector)) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(output(collector), input(splitter)) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(output(scheduler), input(fused)) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(output(splitter), input(serializer)) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(output(fused), input(serializer)) ==
      TypeCompatibility.Direct)
    assert(output(fused).payload == output(splitter).payload)
    assert(output(fused).semantics == output(splitter).semantics)
  }

  it should "reject an implicit datatype change at its input" in {
    val producer = BlockOrchestrationContracts.scheduler(
      ScalarFormat.UInt(32), 64)
    val fused = P3FusedSparseBoundaryContracts
      .fusedSparseMapBlockCollector(UInt16, 64)
    val compatibility = TypeCompatibility.ports(output(producer), input(fused))
    assert(!compatibility.directlyConnectable)
    assert(compatibility.isInstanceOf[
      TypeCompatibility.ExplicitAdapterRequired])
  }

  it should "remain a policy-valid experiment-only contract" in {
    val fused = P3FusedSparseBoundaryContracts
      .fusedSparseMapBlockCollector(UInt16, 64)
    assert(fused.reuseScope == ReuseScope.FamilyCore("p3-experiment"))
    assert(CategoryContractPolicy.validate(fused).isEmpty)
  }
}
