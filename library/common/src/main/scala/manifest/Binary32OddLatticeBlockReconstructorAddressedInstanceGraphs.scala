/*
 * ReMoZ | manifest | Binary32OddLatticeBlockReconstructorAddressedInstanceGraphs
 *
 * Standalone native service graph for checked addressed BOL1 reconstruction.
 * - Method: service64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Standalone native service graph for checked addressed BOL1 reconstruction. */
object Binary32OddLatticeBlockReconstructorAddressedInstanceGraphs {
  val service64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-block-reconstructor-addressed64-service"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * The retained raw store and checked candidate reconstructor are private
    * implementation identities. Parser/reconstructor request-response ownership
    * wiring belongs to the eventual codec parent, not to a fabricated graph edge.
    */
  def service64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract =
      Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructor(64)
    ModuleInstanceGraph.build(
      service64Identity,
      Vector(entry("reconstructor64", contract)),
      Vector.empty
    )
  }
}
