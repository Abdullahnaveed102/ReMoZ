/*
 * ReMoZ | manifest | Binary32OddLatticeFrameCompressorInstanceGraphs
 *
 * Truthful native decomposition of the complete scalar-byte BOL1 forward path.
 * - Method: connected64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Truthful native decomposition of the complete scalar-byte BOL1 forward path. */
object Binary32OddLatticeFrameCompressorInstanceGraphs {
  val connected64Identity: ModuleIdentity =
    Binary32OddLatticeFrameCompressorContracts.identity

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Exact three-node implementation selected by the block-64 frame top.
    *
    * The controller node owns config validation, header/block field
    * construction, the output mux, tag derivation, marker/count validation,
    * result aggregation, and child reset. Header `done`, block `error`, and
    * block `busy` are not consumed by the RTL and therefore are intentionally
    * absent rather than represented by fictitious edges.
    */
  def connected64(
      moduleId: Int = 740
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val controller = entry(
      "controller",
      Binary32OddLatticeFrameCompressorContracts.controller(64, moduleId)
    )
    val headerSerializer = entry(
      "header-serializer64",
      Binary32OddLatticeFrameHeaderContracts.serializer(64)
    )
    val blockCompressor = entry(
      "block-compressor64",
      Binary32OddLatticeBlockCompressorAddressedContracts.compressor(64)
    )

    ModuleInstanceGraph.build(
      connected64Identity,
      Vector(controller, headerSerializer, blockCompressor),
      Vector(
        ModuleInstanceEdge(
          controller.identity,
          "header_command",
          headerSerializer.identity,
          "in"
        ),
        ModuleInstanceEdge(
          headerSerializer.identity,
          "out",
          controller.identity,
          "header_out"
        ),
        ModuleInstanceEdge(
          headerSerializer.identity,
          "error",
          controller.identity,
          "header_error"
        ),
        ModuleInstanceEdge(
          controller.identity,
          "block_command",
          blockCompressor.identity,
          "command"
        ),
        ModuleInstanceEdge(
          controller.identity,
          "block_in",
          blockCompressor.identity,
          "in"
        ),
        ModuleInstanceEdge(
          blockCompressor.identity,
          "out",
          controller.identity,
          "block_out"
        ),
        ModuleInstanceEdge(
          blockCompressor.identity,
          "completion",
          controller.identity,
          "block_completion"
        )
      )
    )
  }
}
