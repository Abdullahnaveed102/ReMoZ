/*
 * ReMoZ | manifest | Binary32OddLatticeBlockPayloadDecompressorAddressedInstanceGraphs
 *
 * Truthful native parser-to-reconstructor graph for one strict BOL1 block.
 * - Method: connected64.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.ModuleIdentity

/** Truthful native parser-to-reconstructor graph for one strict BOL1 block. */
object Binary32OddLatticeBlockPayloadDecompressorAddressedInstanceGraphs {
  val connected64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-block-payload-decompressor-addressed64"
  )

  /**
    * Header parsing, command/tag derivation, outer byte routing, completion,
    * error aggregation, and whole-frame abort remain graph-boundary duties of
    * the future complete codec parent.
    */
  def connected64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val parser =
      Binary32OddLatticeBlockPayloadParserAddressedContracts.parser(64)
    val reconstructor =
      Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructor(64)
    val parserId = ModuleInstanceIdentity.requireForContract("parser64", parser)
    val reconstructorId =
      ModuleInstanceIdentity.requireForContract("reconstructor64", reconstructor)

    ModuleInstanceGraph.build(
      connected64Identity,
      Vector(
        ModuleInstanceEntry(parserId, parser),
        ModuleInstanceEntry(reconstructorId, reconstructor)
      ),
      Vector(
        ModuleInstanceEdge(parserId, "descriptor", reconstructorId, "descriptor"),
        ModuleInstanceEdge(reconstructorId, "read", parserId, "read"),
        ModuleInstanceEdge(parserId, "read_out", reconstructorId, "read_out"),
        ModuleInstanceEdge(reconstructorId, "release", parserId, "release")
      )
    )
  }
}
