/*
 * ReMoZ | manifest | SzpFp32NumericContractsSpec
 *
 * - Publish six schema-valid generic services.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema.ModuleContract
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the generic SZp numeric foundation to schema-valid native contracts. */
class SzpFp32NumericContractsSpec extends AnyFlatSpec {
  behavior of "upstream SZp reusable numeric contracts"

  it should "publish six schema-valid generic services" in {
    val contracts: Vector[ModuleContract] = Vector(
      Binary64ArithmeticContracts.addSubtract,
      Binary64ArithmeticContracts.divide,
      Binary64ArithmeticContracts.multiply,
      FloatingIntegerConversionContracts.widen,
      FloatingIntegerConversionContracts.truncate,
      FloatingIntegerConversionContracts.signedToBinary32)
    assert(contracts.map(_.identity).distinct.size == contracts.size)
    contracts.foreach { candidate =>
      val issues = CategoryContractPolicy.validate(candidate)
      assert(issues.isEmpty, s"${candidate.identity}: ${issues.mkString("; ")}")
    }
  }
}
