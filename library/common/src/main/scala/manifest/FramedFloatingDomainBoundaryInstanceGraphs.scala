/*
 * ReMoZ | manifest | FramedFloatingDomainBoundaryInstanceGraphs
 *
 * Strict native graph for the exact lane-preserving floating-domain pair.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Strict native graph for the exact lane-preserving floating-domain pair. */
object FramedFloatingDomainBoundaryInstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.framed-floating-domain-round-trip"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /** Source frame -> canonical domain record -> exact source frame. */
  def roundTrip(
      format: ScalarFormat,
      lanes: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val splitter = entry(
      "splitter",
      FramedFloatingDomainBoundaryContracts.splitter(format, lanes)
    )
    val joiner = entry(
      "joiner",
      FramedFloatingDomainBoundaryContracts.joiner(format, lanes)
    )
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(splitter, joiner),
      Vector(ModuleInstanceEdge(splitter.identity, "out", joiner.identity, "in"))
    )
  }
}
