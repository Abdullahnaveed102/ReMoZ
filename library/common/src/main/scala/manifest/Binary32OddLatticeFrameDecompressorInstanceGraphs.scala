/*
 * ReMoZ | manifest | Binary32OddLatticeFrameDecompressorInstanceGraphs
 *
 * Truthful native decomposition of the complete scalar-byte BOL1 inverse.
 * - Method: connected64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Truthful native decomposition of the complete scalar-byte BOL1 inverse. */
object Binary32OddLatticeFrameDecompressorInstanceGraphs {
  val connected64Identity: ModuleIdentity =
    Binary32OddLatticeFrameDecompressorContracts.identity

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Exact three-node implementation selected by the block-64 frame top.
    *
    * The controller node denotes the routing and lifecycle logic implemented
    * directly in the parent module.  It is explicit because frame bytes are
    * statefully routed to either child, header metadata is converted into block
    * commands, block output is revalidated, and child status is joined; none of
    * those relationships is a legal direct header-parser-to-block-inverse edge.
    */
  def connected64(
      moduleId: Int = 741
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val controller = entry(
      "controller",
      Binary32OddLatticeFrameDecompressorContracts.controller(64, moduleId)
    )
    val headerParser = entry(
      "header-parser64",
      Binary32OddLatticeFrameHeaderContracts.parser(64)
    )
    val blockInverse = entry(
      "block-inverse64",
      Binary32OddLatticeBlockPayloadDecompressorAddressedContracts
        .decompressor(64)
    )

    ModuleInstanceGraph.build(
      connected64Identity,
      Vector(controller, headerParser, blockInverse),
      Vector(
        ModuleInstanceEdge(
          controller.identity,
          "header_in",
          headerParser.identity,
          "in"
        ),
        ModuleInstanceEdge(
          headerParser.identity,
          "out",
          controller.identity,
          "header"
        ),
        ModuleInstanceEdge(
          headerParser.identity,
          "error",
          controller.identity,
          "header_error"
        ),
        ModuleInstanceEdge(
          controller.identity,
          "block_command",
          blockInverse.identity,
          "command"
        ),
        ModuleInstanceEdge(
          controller.identity,
          "block_in",
          blockInverse.identity,
          "in"
        ),
        ModuleInstanceEdge(
          blockInverse.identity,
          "decision",
          controller.identity,
          "block_decision"
        ),
        ModuleInstanceEdge(
          blockInverse.identity,
          "reconstructed",
          controller.identity,
          "block_reconstructed"
        ),
        ModuleInstanceEdge(
          blockInverse.identity,
          "error",
          controller.identity,
          "block_error"
        ),
        ModuleInstanceEdge(
          blockInverse.identity,
          "busy",
          controller.identity,
          "block_busy"
        )
      )
    )
  }
}
