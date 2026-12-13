/*
 * ReMoZ | manifest | Binary32OddLatticeBlockPayloadSerializerAddressedInstanceGraphs
 *
 * Native service and scheduler/serializer handshake graphs for BOL1 blocks.
 * - Methods: service64, scheduled64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native service and scheduler/serializer handshake graphs for BOL1 blocks. */
object Binary32OddLatticeBlockPayloadSerializerAddressedInstanceGraphs {
  val service64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-block-payload-serializer64-service"
  )
  val scheduled64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-block-commit-serializer64"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def service64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract =
      Binary32OddLatticeBlockPayloadSerializerAddressedContracts.serializer(64)
    ModuleInstanceGraph.build(
      service64Identity,
      Vector(entry("serializer64", contract)),
      Vector.empty
    )
  }

  /**
    * Only the direct command/outcome handshake is internal to this composition.
    * Strict selection, frame error-bound supply, raw/candidate addressed stores,
    * BOL1 bytes, owner releases, completion, error, and busy remain truthful
    * graph-boundary ports owned by the eventual complete codec parent.
    */
  def scheduled64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val scheduler =
      Binary32OddLatticeBlockCommitReleaseSchedulerContracts.scheduler(64)
    val serializer =
      Binary32OddLatticeBlockPayloadSerializerAddressedContracts.serializer(64)
    val schedulerId =
      ModuleInstanceIdentity.requireForContract("scheduler64", scheduler)
    val serializerId =
      ModuleInstanceIdentity.requireForContract("serializer64", serializer)

    ModuleInstanceGraph.build(
      scheduled64Identity,
      Vector(
        entry("scheduler64", scheduler),
        entry("serializer64", serializer)
      ),
      Vector(
        ModuleInstanceEdge(
          schedulerId,
          "serializer_command",
          serializerId,
          "command"
        ),
        ModuleInstanceEdge(
          serializerId,
          "outcome",
          schedulerId,
          "serializer_outcome"
        )
      )
    )
  }
}
