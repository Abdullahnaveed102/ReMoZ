/*
 * ReMoZ | manifest | Binary64NearestEvenIntegerConversionNativeContractsSpec
 *
 * - Publish two strict generic interface adapters.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class Binary64NearestEvenIntegerConversionNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "nearest-even binary64/int64 conversion contracts"

  it should "publish two strict generic interface adapters" in {
    val contracts = Vector(
      Binary64NearestEvenIntegerConversionContracts.toSigned,
      Binary64NearestEvenIntegerConversionContracts.fromUnsigned)
    contracts.foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString("; "))
    }
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }
}
