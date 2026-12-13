/*
 * ReMoZ | manifest | PositionFlagBitmapInstanceGraphs
 *
 * Native physical-byte graph for the reciprocal position-bitmap pair.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native physical-byte graph for the reciprocal position-bitmap pair. */
object PositionFlagBitmapInstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.position-flag-bitmap-round-trip"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Declares only the directly wired byte edge.  The two configuration ports
    * remain parent-owned and must receive the same authoritative count.
    */
  def roundTrip(
      maxPositions: Int = 64
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val packer = entry(
      "packer", PositionFlagBitmapContracts.packer(maxPositions))
    val parser = entry(
      "parser", PositionFlagBitmapContracts.parser(maxPositions))

    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(packer, parser),
      Vector(ModuleInstanceEdge(
        packer.identity,
        "out",
        parser.identity,
        "in"
      ))
    )
  }
}
