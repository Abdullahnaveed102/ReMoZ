/*
 * ReMoZ | manifest | FloatingDomainBlockArtifactInstanceGraphs
 *
 * Fully native reciprocal service graph for one retained floating-domain block.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Fully native reciprocal service graph for one retained floating-domain block. */
object FloatingDomainBlockArtifactInstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.floating-domain-block-artifact-addressed-round-trip"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Connects every ownership and addressed-service channel between the block
    * owner and its exact replay client. Store input and reconstructed BlockSample
    * output remain the graph's external data boundaries; error and busy remain
    * externally observable on both nodes.
    */
  def roundTrip(
      format: ScalarFormat,
      maxBlockSize: Int = 64,
      maxSideItems: Int = 16,
      useExplicitBlockRam: Boolean = false
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val store = entry(
      "store",
      FloatingDomainBlockArtifactContracts.store(
        format,
        maxBlockSize,
        maxSideItems,
        useExplicitBlockRam
      )
    )
    val replay = entry(
      "replay",
      FloatingDomainBlockArtifactContracts.replay(
        format,
        maxBlockSize,
        maxSideItems
      )
    )

    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(store, replay),
      Vector(
        ModuleInstanceEdge(
          store.identity, "descriptor", replay.identity, "descriptor"),
        ModuleInstanceEdge(
          replay.identity, "dense_read", store.identity, "dense_read"),
        ModuleInstanceEdge(
          store.identity, "dense_out", replay.identity, "dense_in"),
        ModuleInstanceEdge(
          replay.identity, "side_read", store.identity, "side_read"),
        ModuleInstanceEdge(
          store.identity, "side_out", replay.identity, "side_in"),
        ModuleInstanceEdge(
          replay.identity, "raw_read", store.identity, "raw_read"),
        ModuleInstanceEdge(
          store.identity, "raw_out", replay.identity, "raw_in"),
        ModuleInstanceEdge(
          replay.identity, "release", store.identity, "release")
      )
    )
  }
}
