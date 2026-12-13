/*
 * ReMoZ | manifest | Binary32OddLatticeBlockCostInstanceGraphs
 *
 * Native service and owner-to-cost graphs for exact BOL1 block accounting.
 * - Methods: service64, storeToCost64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native service and owner-to-cost graphs for exact BOL1 block accounting. */
object Binary32OddLatticeBlockCostInstanceGraphs {
  val service64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-block-cost64-service"
  )
  val storeToCost64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-store64-to-bol1-block-cost64"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def service64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract = Binary32OddLatticeBlockCostContracts.calculator(64)
    ModuleInstanceGraph.build(
      service64Identity,
      Vector(entry("blockcost64", contract)),
      Vector.empty
    )
  }

  /** The durable owner's one-shot scalar descriptor is the sole direct edge. */
  def storeToCost64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val store =
      Binary32OddLatticeCandidateArtifactStoreContracts.store(64)
    val cost = Binary32OddLatticeBlockCostContracts.calculator(64)
    val storeId = ModuleInstanceIdentity.requireForContract("store64", store)
    val costId = ModuleInstanceIdentity.requireForContract("blockcost64", cost)
    ModuleInstanceGraph.build(
      storeToCost64Identity,
      Vector(entry("store64", store), entry("blockcost64", cost)),
      Vector(
        ModuleInstanceEdge(storeId, "descriptor", costId, "descriptor")
      )
    )
  }
}
