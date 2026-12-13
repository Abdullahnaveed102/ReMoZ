/*
 * ReMoZ | manifest | RawBlockArtifactStoreInstanceGraphs
 *
 * Standalone native service graph for the selected binary32 raw owner.
 * - Method: serviceBinary32Block64.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Standalone native service graph for the selected binary32 raw owner. */
object RawBlockArtifactStoreInstanceGraphs {
  val serviceBinary32Block64Identity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.raw-block-artifact-store-binary32-block64-service"
    )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def serviceBinary32Block64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract =
      RawBlockArtifactStoreContracts.store(ScalarFormat.binary32, 64)
    ModuleInstanceGraph.build(
      serviceBinary32Block64Identity,
      Vector(entry("rawstore64", contract)),
      Vector.empty
    )
  }
}
