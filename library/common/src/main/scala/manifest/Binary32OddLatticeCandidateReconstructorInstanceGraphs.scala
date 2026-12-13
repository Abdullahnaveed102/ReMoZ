/*
 * ReMoZ | manifest | Binary32OddLatticeCandidateReconstructorInstanceGraphs
 *
 * Truthful native graphs for the binary32 odd-lattice candidate reconstructor.
 * - Methods: proofToReconstructor64, service64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Truthful native graphs for the binary32 odd-lattice candidate reconstructor. */
object Binary32OddLatticeCandidateReconstructorInstanceGraphs {
  val proofToReconstructor64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-proof64-to-candidate-reconstructor64"
  )

  val service64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-candidate-reconstructor64-service"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Truthful direct compatibility exposed by the native descriptors:
    * proof-block status drives the reconstructor descriptor, and the checked
    * candidate stream connects directly.
    */
  def proofToReconstructor64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val proof = Binary32OddLatticeProofBlockContracts.block(64)
    val reconstructor =
      Binary32OddLatticeCandidateReconstructorContracts.reconstructor(64)
    val proofId = ModuleInstanceIdentity.requireForContract("proof64", proof)
    val reconstructorId =
      ModuleInstanceIdentity.requireForContract("reconstructor64", reconstructor)
    ModuleInstanceGraph.build(
      proofToReconstructor64Identity,
      Vector(entry("proof64", proof), entry("reconstructor64", reconstructor)),
      Vector(
        ModuleInstanceEdge(proofId, "decision", reconstructorId, "descriptor"),
        ModuleInstanceEdge(proofId, "candidate", reconstructorId, "candidate")
      )
    )
  }

  /** Internal micro-steps stay parent-owned; only the external native service exists. */
  def service64: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract = Binary32OddLatticeCandidateReconstructorContracts.reconstructor(64)
    ModuleInstanceGraph.build(
      service64Identity,
      Vector(entry("reconstructor", contract)),
      Vector.empty
    )
  }
}
