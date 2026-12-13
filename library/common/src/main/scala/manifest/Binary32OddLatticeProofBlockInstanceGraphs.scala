/*
 * ReMoZ | manifest | Binary32OddLatticeProofBlockInstanceGraphs
 *
 * Truthful native service graph for the parameterized proof-block boundary.
 * - Methods: service64, rawStoreToProof64.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Truthful native service graph for the parameterized proof-block boundary. */
object Binary32OddLatticeProofBlockInstanceGraphs {
  val service64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-proof-block64-service"
  )
  val rawStoreToProof64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-raw-store64-proof64-read-service"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * The internal primitive orchestration is not modeled as direct native
    * edges because each boundary requires retained metadata, addressed replay,
    * or status-gated control owned by this parent block.
    */
  def service64: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract = Binary32OddLatticeProofBlockContracts.block(maxBlockSize = 64)
    ModuleInstanceGraph.build(
      service64Identity,
      Vector(entry("proofblock", contract)),
      Vector.empty
    )
  }

  /**
    * The proof block drives only the addressed raw-read request, and the raw
    * owner returns only the matching response. Configuration, sample capture,
    * descriptor observation, release, error, and busy coordination remain
    * external parent-pipeline responsibilities and are intentionally absent.
    */
  def rawStoreToProof64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val rawStore =
      RawBlockArtifactStoreContracts.store(ScalarFormat.binary32, 64)
    val proof = Binary32OddLatticeProofBlockContracts.block(64)
    val rawStoreId =
      ModuleInstanceIdentity.requireForContract("rawstore64", rawStore)
    val proofId = ModuleInstanceIdentity.requireForContract("proof64", proof)
    ModuleInstanceGraph.build(
      rawStoreToProof64Identity,
      Vector(entry("rawstore64", rawStore), entry("proof64", proof)),
      Vector(
        ModuleInstanceEdge(proofId, "raw_read", rawStoreId, "read"),
        ModuleInstanceEdge(rawStoreId, "read_out", proofId, "raw_response")
      )
    )
  }
}
