/*
 * ReMoZ | manifest | Binary32OddLatticeFrameHeaderInstanceGraphs
 *
 * Native port-compatibility graph for the exact BOL1 header prefix boundary.
 * - Method: prefixConnection64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Native port-compatibility graph for the exact BOL1 header prefix boundary.
  *
  * This object intentionally does not claim a reciprocal codec graph.  A
  * nonempty serializer transaction leaves its surrounding frame open, so a
  * parent must insert the declared sample payload and final frame end before
  * another header may start.  The graph proves only that the paired prefix
  * byte ports are directly connectable.
  */
object Binary32OddLatticeFrameHeaderInstanceGraphs {
  val prefixConnection64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-header-prefix-connection64"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Serializer prefix bytes are type-compatible with the strict parser.
    *
    * This connection can execute as a closed standalone transaction only when
    * sourceItemCount is zero.  For a nonzero source count it is a structural
    * compatibility witness only: the omitted parent owns payload routing,
    * eventual frame end, and exclusion of a subsequent frameStart.  It neither
    * contains a sample payload nor denotes a codec or general round trip.
    */
  def prefixConnection64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val serializer = entry(
      "serializer64",
      Binary32OddLatticeFrameHeaderContracts.serializer(64)
    )
    val parser = entry(
      "parser64",
      Binary32OddLatticeFrameHeaderContracts.parser(64)
    )
    ModuleInstanceGraph.build(
      prefixConnection64Identity,
      Vector(serializer, parser),
      Vector(
        ModuleInstanceEdge(
          serializer.identity,
          "out",
          parser.identity,
          "in"
        )
      )
    )
  }
}
