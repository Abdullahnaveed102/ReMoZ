/*
 * ReMoZ | manifest | Binary32OddLatticeBlockScheduledSerializerAddressedInstanceGraphs
 *
 * Native wrapper service graph and link to its verified child composition.
 * - Methods: service64, implementation64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native wrapper service graph and link to its verified child composition. */
object Binary32OddLatticeBlockScheduledSerializerAddressedInstanceGraphs {
  val service64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-block-scheduled-serializer-addressed64-service"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /** The wrapper as one reusable native service with all physical ports exposed. */
  def service64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract =
      Binary32OddLatticeBlockScheduledSerializerAddressedContracts.serializer(64)
    ModuleInstanceGraph.build(
      service64Identity,
      Vector(entry("scheduledserializer64", contract)),
      Vector.empty
    )
  }

  /**
    * The exact two-child implementation graph used by the wrapper. Only command
    * and outcome are internal edges; every store, byte, release, completion,
    * diagnostic, and busy interface remains at the wrapper boundary.
    */
  def implementation64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] =
    Binary32OddLatticeBlockPayloadSerializerAddressedInstanceGraphs.scheduled64
}
