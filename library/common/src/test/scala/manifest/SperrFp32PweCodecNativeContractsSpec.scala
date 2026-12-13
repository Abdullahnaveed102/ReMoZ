/*
 * ReMoZ | manifest | SperrFp32PweCodecNativeContractsSpec
 *
 * - Publish a strict reciprocal selected-profile pair.
 * - Connect complete forward bytes directly to the inverse.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the public byte-exact forward/inverse SPERR profile boundary. */
class SperrFp32PweCodecNativeContractsSpec extends AnyFlatSpec {
  behavior of "complete SPERR FP32 PWE native contracts"

  it should "publish a strict reciprocal selected-profile pair" in {
    val contracts = Vector(
      SperrFp32PweCodecContracts.compressor,
      SperrFp32PweCodecContracts.decompressor)
    contracts.foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.category == ModuleCategory.FormatEncapsulation)
      assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
      assert(contract.reuseScope == ReuseScope.PipelineRecipe("sperr"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
    assert(SperrFp32PweCodecContracts.compressor.correctness ==
      CorrectnessClass.AbsoluteErrorBound("cfg.pwe_bits"))
  }

  it should "connect complete forward bytes directly to the inverse" in {
    val graph = SperrFp32PweCodecContracts.roundTrip.fold(
      issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
  }
}
