/*
 * ReMoZ | manifest | Binary32OddLatticeBlockPayloadParserAddressedInstanceGraphs
 *
 * Standalone native service graph for the strict addressed BOL1 block parser.
 * - Method: service64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Standalone native service graph for the strict addressed BOL1 block parser. */
object Binary32OddLatticeBlockPayloadParserAddressedInstanceGraphs {
  val service64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-block-payload-parser64-service"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * The reusable bitmap, reservoir, bound decoder, radius deriver, and private
    * addressed store are implementation identities, not public graph nodes.
    * Complete header routing, reconstruction, release scheduling, and whole-frame
    * abort remain responsibilities of the eventual codec parent.
    */
  def service64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract =
      Binary32OddLatticeBlockPayloadParserAddressedContracts.parser(64)
    ModuleInstanceGraph.build(
      service64Identity,
      Vector(entry("parser64", contract)),
      Vector.empty
    )
  }
}
