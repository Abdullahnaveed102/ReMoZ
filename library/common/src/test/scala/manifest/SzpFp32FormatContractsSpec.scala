/*
 * ReMoZ | manifest | SzpFp32FormatContractsSpec
 *
 * - Publish reciprocal exact header boundaries.
 * - Publish the family-specific log2f-compatible block boundary.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import org.scalatest.flatspec.AnyFlatSpec

/** Locks exact SZp format primitives to schema-valid native contracts. */
class SzpFp32FormatContractsSpec extends AnyFlatSpec {
  behavior of "selected upstream SZp FP32 format contracts"

  it should "publish reciprocal exact header boundaries" in {
    val serializer = SzpFp32FormatContracts.headerSerializer
    val parser = SzpFp32FormatContracts.headerParser
    assert(serializer.inverse.contains(parser.identity))
    assert(parser.inverse.contains(serializer.identity))
    assert(serializer.ports.find(_.name == "out").get.payload ==
      parser.ports.find(_.name == "in").get.payload)
    assert(CategoryContractPolicy.validate(serializer).isEmpty,
      CategoryContractPolicy.validate(serializer).mkString("; "))
    assert(CategoryContractPolicy.validate(parser).isEmpty,
      CategoryContractPolicy.validate(parser).mkString("; "))
  }

  it should "publish the family-specific log2f-compatible block boundary" in {
    val width = SzpFp32FormatContracts.upstreamWidth(64)
    assert(width.reuseScope == ReuseScope.FamilyCore("szp"))
    assert(CategoryContractPolicy.validate(width).isEmpty,
      CategoryContractPolicy.validate(width).mkString("; "))
  }
}
