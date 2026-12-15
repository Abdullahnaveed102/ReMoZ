/*
 * ReMoZ | experiments | P3MinMaxSubstitutionNativeContractsSpec
 *
 * - Accept the same collector boundary as the production service.
 * - Reject a min/max record where a raw sample block is required.
 */

package modularhwcomp.experiments

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.{
  BlockOrchestrationContracts,
  CorrectnessClass,
  ExactBlockBitPackingContracts,
  ReuseScope,
  StallBehavior,
  StateScope,
  ZeroBitmapContracts
}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Freezes the legal and rejected native boundaries for the P3A treatment. */
class P3MinMaxSubstitutionNativeContractsSpec extends AnyFlatSpec {
  behavior of "P3 min/max substitution contracts"

  private val UInt16 = ScalarFormat.UInt(16)

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output"))

  it should "accept the same collector boundary as the production service" in {
    val collector = BlockOrchestrationContracts.collector(UInt16, 64)
    val production =
      ExactBlockBitPackingContracts.sequentialBlockMinMax(UInt16, 64)
    val treatment =
      P3MinMaxSubstitutionContracts.combinationalBlockMinMax(UInt16, 64)

    assert(TypeCompatibility.ports(output(collector), input(production)) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(output(collector), input(treatment)) ==
      TypeCompatibility.Direct)
    assert(output(production).payload == output(treatment).payload)
    assert(output(production).semantics == output(treatment).semantics)
  }

  it should "reject a min/max record where a raw sample block is required" in {
    val treatment =
      P3MinMaxSubstitutionContracts.combinationalBlockMinMax(UInt16, 64)
    val sparseSplitter = ZeroBitmapContracts.splitter(UInt16, 64)
    val compatibility =
      TypeCompatibility.ports(output(treatment), input(sparseSplitter))

    assert(compatibility.isInstanceOf[TypeCompatibility.Incompatible])
    assert(!compatibility.directlyConnectable)
  }

  it should "remain explicitly outside the public generic catalog" in {
    val treatment =
      P3MinMaxSubstitutionContracts.combinationalBlockMinMax(UInt16, 64)
    assert(treatment.identity ==
      P3MinMaxSubstitutionContracts.combinationalIdentity)
    assert(treatment.reuseScope == ReuseScope.FamilyCore("p3-experiment"))
    assert(treatment.stateScope == StateScope.Stateless)
    assert(treatment.stallBehavior == StallBehavior.FullyStallable)
    assert(treatment.correctness == CorrectnessClass.Structural)
    assert(CategoryContractPolicy.validate(treatment).isEmpty)
  }
}
