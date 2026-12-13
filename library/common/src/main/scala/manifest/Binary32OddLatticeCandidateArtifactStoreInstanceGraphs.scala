/*
 * ReMoZ | manifest | Binary32OddLatticeCandidateArtifactStoreInstanceGraphs
 *
 * Native service and proof-to-owner graphs for the durable BOL1 candidate.
 * - Methods: service64, proofToStore64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native service and proof-to-owner graphs for the durable BOL1 candidate. */
object Binary32OddLatticeCandidateArtifactStoreInstanceGraphs {
  val service64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-candidate-artifact-store64-service"
  )
  val proofToStore64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-proof64-to-candidate-artifact-store64"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def service64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract =
      Binary32OddLatticeCandidateArtifactStoreContracts.store(64)
    ModuleInstanceGraph.build(
      service64Identity,
      Vector(entry("candidatestore", contract)),
      Vector.empty
    )
  }

  /** Proof status and the gated candidate stream are the only direct edges. */
  def proofToStore64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val proof = Binary32OddLatticeProofBlockContracts.block(64)
    val store = Binary32OddLatticeCandidateArtifactStoreContracts.store(64)
    val proofId = ModuleInstanceIdentity.requireForContract("proof64", proof)
    val storeId = ModuleInstanceIdentity.requireForContract("store64", store)
    ModuleInstanceGraph.build(
      proofToStore64Identity,
      Vector(entry("proof64", proof), entry("store64", store)),
      Vector(
        ModuleInstanceEdge(proofId, "decision", storeId, "decision"),
        ModuleInstanceEdge(proofId, "candidate", storeId, "candidate_in")
      )
    )
  }
}
