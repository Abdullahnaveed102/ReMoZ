/*
 * ReMoZ | manifest | FloatingSortableKeyInstanceGraphs
 *
 * Native data-only graph for the exact floating sortable-key round trip.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Native data-only graph for the exact floating sortable-key round trip.
  *
  * The sole edge is encoder.out -> decoder.in. Because the transform is an
  * all-pattern bijection, the decoder reconstructs every source stored-bit
  * pattern exactly. No reverse edge, comparison node, NaN-order policy, or
  * floating-point arithmetic is implied by this graph.
  */
object FloatingSortableKeyInstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.floating-sortable-key-round-trip"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /** Exact source stored bits -> format-specific key -> source stored bits. */
  def roundTrip(
      format: ScalarFormat
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val encoder = entry(
      "encoder",
      FloatingSortableKeyContracts.encoder(format)
    )
    val decoder = entry(
      "decoder",
      FloatingSortableKeyContracts.decoder(format)
    )
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(encoder, decoder),
      Vector(
        ModuleInstanceEdge(encoder.identity, "out", decoder.identity, "in")
      )
    )
  }
}
