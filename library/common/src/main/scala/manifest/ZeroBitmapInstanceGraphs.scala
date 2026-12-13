/*
 * ReMoZ | manifest | ZeroBitmapInstanceGraphs
 *
 * Strict native data-edge graphs for the exact zero-bitmap transform.
 * - Methods: splitJoin, blockRoundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Strict native data-edge graphs for the exact zero-bitmap transform.
  *
  * The compactor contract remains a standalone reusable boundary. QSM connects
  * it through fieldwise family adapters between an OffsetBlock and packed-code
  * records, so this file does not invent a direct whole-port QSM edge.
  */
object ZeroBitmapInstanceGraphs {
  val splitJoinIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.zero-bitmap-split-join"
  )
  val blockRoundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.zero-bitmap-block-round-trip"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Declares the one real direct record edge between the canonical splitter
    * and joiner. It models the separately tested joiner(splitter(x)) exact
    * forward reconstruction, but does not claim a reciprocal canonical-form
    * inverse for every independently supplied sparse record.
    */
  def splitJoin(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val splitter = entry(
      "splitter",
      ZeroBitmapContracts.splitter(format, maxBlockSize)
    )
    val joiner = entry(
      "joiner",
      ZeroBitmapContracts.joiner(format, maxBlockSize)
    )

    ModuleInstanceGraph.build(
      splitJoinIdentity,
      Vector(splitter, joiner),
      Vector(
        ModuleInstanceEdge(splitter.identity, "out", joiner.identity, "in")
      )
    )
  }

  /**
    * Places the exact representation transform between the canonical collector
    * and expander. Only the three direct Decoupled block-data edges are named.
    */
  def blockRoundTrip(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val collector = entry(
      "collector",
      BlockOrchestrationContracts.collector(format, maxBlockSize)
    )
    val splitter = entry(
      "splitter",
      ZeroBitmapContracts.splitter(format, maxBlockSize)
    )
    val joiner = entry(
      "joiner",
      ZeroBitmapContracts.joiner(format, maxBlockSize)
    )
    val expander = entry(
      "expander",
      BlockOrchestrationContracts.expander(format, maxBlockSize)
    )
    val entries = Vector(collector, splitter, joiner, expander)
    val edges = entries.sliding(2).map { pair =>
      ModuleInstanceEdge(pair.head.identity, "out", pair.last.identity, "in")
    }.toVector

    ModuleInstanceGraph.build(blockRoundTripIdentity, entries, edges)
  }
}
