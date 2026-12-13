/*
 * ReMoZ | manifest | LsbReservoirInstanceGraphs
 *
 * Native data-only graph for the LSB-first writer/reader reservoir boundary.
 * - Method: scheduledBitstreamPath.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Native data-only graph for the LSB-first writer/reader reservoir boundary.
  *
  * Only the physical word edge is direct. The graph intentionally leaves the
  * reader request schedule and response consumer external because the writer
  * does not preserve field boundaries. A parent also owns frame restart,
  * finish, abort, and error recovery.
  */
object LsbReservoirInstanceGraphs {
  val scheduledBitstreamPathIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.graph.lsb-reservoir-scheduled-bitstream-path"
    )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /**
    * Builds writer.out -> reader.in for one exact physical word width.
    *
    * Exact logical inversion requires a caller to issue normal reads totaling
    * the authoritative logical bit length, segment every read to maxReadBits,
    * and then issue finish. This graph alone is not a field round trip.
    */
  def scheduledBitstreamPath(
      maxFieldBits: Int,
      maxReadBits: Int,
      wordBits: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val writer = entry(
      "writer",
      LsbReservoirContracts.writer(maxFieldBits, wordBits)
    )
    val reader = entry(
      "reader",
      LsbReservoirContracts.reader(maxReadBits, wordBits)
    )

    ModuleInstanceGraph.build(
      scheduledBitstreamPathIdentity,
      Vector(writer, reader),
      Vector(
        ModuleInstanceEdge(
          writer.identity,
          "out",
          reader.identity,
          "in"
        )
      )
    )
  }
}
