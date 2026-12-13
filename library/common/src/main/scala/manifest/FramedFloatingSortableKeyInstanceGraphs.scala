/*
 * ReMoZ | manifest | FramedFloatingSortableKeyInstanceGraphs
 *
 * Strict native graphs for exact framed floating sortable-key conversion.
 * - Methods: roundTripInstances, roundTrip, blockSpine.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Strict native graphs for exact framed floating sortable-key conversion. */
object FramedFloatingSortableKeyInstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.framed-floating-sortable-key-round-trip"
  )
  val blockSpineIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.framed-floating-sortable-key-block-spine"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /** Exact instantiated contracts shared by declarations and physical wiring. */
  final case class RoundTripInstances(
      encoder: ModuleInstanceEntry,
      decoder: ModuleInstanceEntry
  ) {
    val entries: Vector[ModuleInstanceEntry] = Vector(encoder, decoder)
  }

  def roundTripInstances(
      format: ScalarFormat,
      lanes: Int
  ): RoundTripInstances = RoundTripInstances(
    entry("encoder", FramedFloatingSortableKeyContracts.encoder(format, lanes)),
    entry("decoder", FramedFloatingSortableKeyContracts.decoder(format, lanes))
  )

  /** Source frame -> key frame -> exact source frame, for any positive lane count. */
  def roundTrip(
      format: ScalarFormat,
      lanes: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val instances = roundTripInstances(format, lanes)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      instances.entries,
      Vector(ModuleInstanceEdge(
        instances.encoder.identity,
        "out",
        instances.decoder.identity,
        "in"))
    )
  }

  /**
    * A truthful lane-one connection through canonical block orchestration.
    * Scheduler configuration is intentionally parent-owned and therefore is
    * not represented as a fabricated graph edge.
    */
  def blockSpine(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val keyFormat = FramedFloatingSortableKeyContracts.keyFormat(format)
    val encoder = entry(
      "encoder",
      FramedFloatingSortableKeyContracts.encoder(format, lanes = 1)
    )
    val scheduler = entry(
      "scheduler",
      BlockOrchestrationContracts.scheduler(keyFormat, maxBlockSize)
    )
    val collector = entry(
      "collector",
      BlockOrchestrationContracts.collector(keyFormat, maxBlockSize)
    )
    val expander = entry(
      "expander",
      BlockOrchestrationContracts.expander(keyFormat, maxBlockSize)
    )
    val decoder = entry(
      "decoder",
      FramedFloatingSortableKeyContracts.decoder(format, lanes = 1)
    )
    val entries = Vector(encoder, scheduler, collector, expander, decoder)
    val edges = entries.sliding(2).map { pair =>
      ModuleInstanceEdge(pair.head.identity, "out", pair.last.identity, "in")
    }.toVector

    ModuleInstanceGraph.build(blockSpineIdentity, entries, edges)
  }
}
