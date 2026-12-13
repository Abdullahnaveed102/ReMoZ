/*
 * ReMoZ | manifest | DenseSideInstanceGraphs
 *
 * Strict physical data edges for the generic dense/side split-join path.
 * - Method: splitJoin.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Strict physical data edges for the generic dense/side split-join path. */
object DenseSideInstanceGraphs {
  val graphIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.dense-side-split-join-data-path"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Declares only the two direct Decoupled data connections. The splitter's
    * error pulse and enclosing frame-count validation remain external ports;
    * they are not misrepresented as implicit graph control.
    */
  def splitJoin(
      denseBits: Int,
      sideBits: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val splitter = entry(
      "splitter",
      DenseSideContracts.splitter(denseBits, sideBits)
    )
    val joiner = entry(
      "joiner",
      DenseSideContracts.joiner(denseBits, sideBits)
    )

    ModuleInstanceGraph.build(
      graphIdentity,
      Vector(splitter, joiner),
      Vector(
        ModuleInstanceEdge(splitter.identity, "dense", joiner.identity, "dense"),
        ModuleInstanceEdge(splitter.identity, "side", joiner.identity, "side")
      )
    )
  }
}
