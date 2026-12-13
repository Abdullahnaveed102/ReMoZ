/*
 * ReMoZ | manifest | MsbFixedFieldInstanceGraphs
 *
 * Native direct data graph for one fixed-width MSB packer/parser pair.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native direct data graph for one fixed-width MSB packer/parser pair. */
object MsbFixedFieldInstanceGraphs {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.generic.msb-fixed-field-round-trip"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  def roundTrip(
      fieldWidth: Int,
      maxFields: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val packer = entry(
      "packer",
      MsbFixedFieldContracts.packer(fieldWidth, maxFields)
    )
    val parser = entry(
      "parser",
      MsbFixedFieldContracts.parser(fieldWidth, maxFields)
    )

    ModuleInstanceGraph.build(
      identity,
      Vector(packer, parser),
      Vector(
        ModuleInstanceEdge(
          packer.identity,
          "out",
          parser.identity,
          "in"
        )
      )
    )
  }
}
