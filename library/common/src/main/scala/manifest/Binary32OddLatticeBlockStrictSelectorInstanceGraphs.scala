/*
 * ReMoZ | manifest | Binary32OddLatticeBlockStrictSelectorInstanceGraphs
 *
 * Native standalone and dual-owner BOL1 strict-selection graphs.
 * - Methods: service64, dualOwner64.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native standalone and dual-owner BOL1 strict-selection graphs. */
object Binary32OddLatticeBlockStrictSelectorInstanceGraphs {
  val service64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-strict-selector64-service"
  )
  val dualOwner64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-dual-owner64-selection"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def service64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract =
      Binary32OddLatticeBlockStrictSelectorContracts.selector(64)
    ModuleInstanceGraph.build(
      service64Identity,
      Vector(entry("selector64", contract)),
      Vector.empty
    )
  }

  /**
    * Exact decision spine. Configuration/sample ingress, addressed reads, and
    * release occur at the graph boundary; only truthful native token edges are
    * represented here.
    */
  def dualOwner64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val raw = RawBlockArtifactStoreContracts.store(ScalarFormat.binary32, 64)
    val candidate =
      Binary32OddLatticeCandidateArtifactStoreContracts.store(64)
    val cost = Binary32OddLatticeBlockCostContracts.calculator(64)
    val selector =
      Binary32OddLatticeBlockStrictSelectorContracts.selector(64)

    val rawId = ModuleInstanceIdentity.requireForContract("rawstore64", raw)
    val candidateId =
      ModuleInstanceIdentity.requireForContract("candidatestore64", candidate)
    val costId = ModuleInstanceIdentity.requireForContract("blockcost64", cost)
    val selectorId =
      ModuleInstanceIdentity.requireForContract("selector64", selector)

    ModuleInstanceGraph.build(
      dualOwner64Identity,
      Vector(
        entry("rawstore64", raw),
        entry("candidatestore64", candidate),
        entry("blockcost64", cost),
        entry("selector64", selector)
      ),
      Vector(
        ModuleInstanceEdge(
          candidateId,
          "descriptor",
          costId,
          "descriptor"
        ),
        ModuleInstanceEdge(costId, "cost", selectorId, "cost"),
        ModuleInstanceEdge(
          rawId,
          "descriptor",
          selectorId,
          "raw_descriptor"
        )
      )
    )
  }
}
