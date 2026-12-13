/*
 * ReMoZ | manifest | SperrRestorationAndFramingNativeContractsSpec
 *
 * - Publish four strict schema-1.7 contracts.
 * - Keep the narrower generic and every SPERR boundary family scoped.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the final numeric adapter, restoration, and official-file boundaries. */
class SperrRestorationAndFramingNativeContractsSpec extends AnyFlatSpec {
  behavior of "SPERR restoration and framing native contracts"

  private val contracts = Vector(
    Binary64FiniteToBinary32Contracts.service,
    SperrFp32TileRestorerContracts.service,
    SperrFp32StreamFramingContracts.assembler,
    SperrFp32StreamFramingContracts.parser)

  it should "publish four strict schema-1.7 contracts" in {
    contracts.foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        s"${contract.identity.value}: " +
          CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }

  it should "keep the narrower generic and every SPERR boundary family scoped" in {
    assert(Binary64FiniteToBinary32Contracts.service.reuseScope ==
      ReuseScope.GenericPrimitive)
    assert(SperrFp32TileRestorerContracts.service.reuseScope ==
      ReuseScope.FamilyCore("sperr"))
    assert(SperrFp32StreamFramingContracts.assembler.reuseScope ==
      ReuseScope.FormatBoundary("sperr"))
    assert(SperrFp32StreamFramingContracts.parser.reuseScope ==
      ReuseScope.FormatBoundary("sperr"))
  }

  it should "make finite nearest-even narrowing machine readable" in {
    val policy = Binary64FiniteToBinary32Contracts.service
      .numericOperationPolicy.get
    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.nan == NaNPolicy.Reject)
    assert(policy.infinity == InfinityPolicy.Reject)
    assert(policy.overflow == OverflowPolicy.Reject)
    assert(policy.correctlyRoundedDestination.contains(
      NumericFieldReference("out", "stored_bits")))
    assert(Binary64FiniteToBinary32Contracts.result.fields.map(_.format) ==
      Vector(ScalarFormat.binary32, ScalarFormat.UInt(1), ScalarFormat.UInt(5)))
  }

  it should "publish a directly compatible official-byte round trip" in {
    val graph = SperrFp32StreamFramingContracts.roundTrip.fold(
      issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
    assert(SperrFp32StreamFramingContracts.assembler.inverse.contains(
      SperrFp32StreamFramingContracts.parserIdentity))
    assert(SperrFp32StreamFramingContracts.parser.inverse.contains(
      SperrFp32StreamFramingContracts.assemblerIdentity))
  }
}
