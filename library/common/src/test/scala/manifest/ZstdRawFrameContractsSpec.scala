/*
 * ReMoZ | manifest | ZstdRawFrameContractsSpec
 *
 * - Publish reciprocal schema-valid exact format boundaries.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the reusable native Zstandard boundary to reciprocal strict contracts. */
class ZstdRawFrameContractsSpec extends AnyFlatSpec {
  behavior of "bounded native Zstandard raw-frame contracts"

  it should "publish reciprocal schema-valid exact format boundaries" in {
    val encoder = ZstdRawFrameContracts.encoder(8192)
    val decoder = ZstdRawFrameContracts.decoder(8192)
    assert(encoder.inverse.contains(decoder.identity))
    assert(decoder.inverse.contains(encoder.identity))
    assert(encoder.reuseScope == ReuseScope.FormatBoundary("zstd"))
    assert(encoder.ports.find(_.name == "out").get.payload ==
      decoder.ports.find(_.name == "in").get.payload)
    assert(encoder.ports.find(_.name == "in").get.payload ==
      decoder.ports.find(_.name == "out").get.payload)
    assert(CategoryContractPolicy.validate(encoder).isEmpty,
      CategoryContractPolicy.validate(encoder).mkString("; "))
    assert(CategoryContractPolicy.validate(decoder).isEmpty,
      CategoryContractPolicy.validate(decoder).mkString("; "))
  }
}
