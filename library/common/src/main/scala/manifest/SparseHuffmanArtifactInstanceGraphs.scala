/*
 * ReMoZ | manifest | SparseHuffmanArtifactInstanceGraphs
 *
 * Native direct-data graph for validated sparse-Huffman artifact construction.
 * - Method: validatedTreeToCodebook.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Native direct-data graph for validated sparse-Huffman artifact construction.
  *
  * The graph models only the record path:
  *
  * unchecked histogram -> validator -> trusted iterative tree builder
  *   -> trusted parent-table converter -> explicit codebook
  *
  * Error pulses and reset/recovery coordination remain parent responsibilities.
  * The public tree/codebook fork in the atomic artifact wrapper is also not
  * hidden here: it requires explicit two-consumer handshake control.
  */
object SparseHuffmanArtifactInstanceGraphs {
  val validatedTreeToCodebookIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.graph.sparse-huffman-validated-tree-codebook"
    )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /**
    * Builds the three-node/two-edge checked data path.
    *
    * Both downstream modules disable their duplicate checks only because their
    * input payloads require the exact validated/builder-canonical provenance
    * produced by the preceding native node.
    */
  def validatedTreeToCodebook(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val validator = entry(
      "histogram-validator",
      SparseHuffmanArtifactContracts.histogramRecordValidator(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        frameIdBits
      )
    )
    val treeBuilder = entry(
      "tree-builder",
      SparseHuffmanArtifactContracts.iterativeTreeBuilder(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        frameIdBits,
        validateInput = false
      )
    )
    val parentTable = entry(
      "parent-table",
      SparseHuffmanArtifactContracts.parentTableCodebook(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits,
        validateInput = false
      )
    )

    ModuleInstanceGraph.build(
      validatedTreeToCodebookIdentity,
      Vector(validator, treeBuilder, parentTable),
      Vector(
        ModuleInstanceEdge(
          validator.identity,
          "out",
          treeBuilder.identity,
          "in"
        ),
        ModuleInstanceEdge(
          treeBuilder.identity,
          "out",
          parentTable.identity,
          "in"
        )
      )
    )
  }
}
