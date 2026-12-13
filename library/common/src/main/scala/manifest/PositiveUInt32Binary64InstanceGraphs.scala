/*
 * ReMoZ | manifest | PositiveUInt32Binary64InstanceGraphs
 *
 * Data-only graph for the restricted positive UInt32 representation path.
 * - Method: restrictedPositiveDomainPath.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Data-only graph for the restricted positive UInt32 representation path.
  *
  * This is not an unconditional round trip. The parent must admit only
  * UInt32 values 1 through 0xffffffff, consume the encoder output only while
  * its same-cycle `valid` level is high, and check the decoder's `valid` level.
  * The graph intentionally has one forward data edge and no combinational
  * cycle; validity control remains an explicit parent responsibility.
  */
object PositiveUInt32Binary64InstanceGraphs {
  val restrictedPositiveDomainIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.positive-uint32-binary64-restricted-domain"
    )

  val externalValidityRequirement: String =
    "External control must admit only UInt32 values 1 through 0xffffffff, " +
      "consume the encoder output only while encoder.valid is high, and " +
      "accept the reconstructed value only while decoder.valid is high."

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /** Builds the one-way encoder-to-decoder data path for the valid domain. */
  def restrictedPositiveDomainPath
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val encoder = entry(
      "uint32-to-binary64",
      PositiveUInt32Binary64Contracts.uint32ToBinary64
    )
    val decoder = entry(
      "binary64-to-uint32",
      PositiveUInt32Binary64Contracts.binary64ToUInt32
    )

    ModuleInstanceGraph.build(
      restrictedPositiveDomainIdentity,
      Vector(encoder, decoder),
      Vector(
        ModuleInstanceEdge(
          encoder.identity,
          "out",
          decoder.identity,
          "in"
        )
      )
    )
  }
}
