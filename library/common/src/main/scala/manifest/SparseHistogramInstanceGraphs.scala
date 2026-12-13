/*
 * ReMoZ | manifest | SparseHistogramInstanceGraphs
 *
 * Native direct-data graphs from symbol frames to validated Huffman artifacts.
 * - Methods: iterativeValidatedArtifactSpine, pipelinedValidatedArtifactSpine,
 *   groupedValidatedArtifactSpine.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Native direct-data graphs from symbol frames to validated Huffman artifacts.
  *
  * Only ReadyValid data records are edges. Configuration, status capture,
  * reset/abort, source-symbol retention for later replay, and final tree or
  * codebook fanout remain explicit parent-controller responsibilities.
  */
object SparseHistogramInstanceGraphs {
  val iterativeValidatedArtifactSpineIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.iterative-sparse-histogram-validated-artifact-spine"
    )
  val pipelinedValidatedArtifactSpineIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.pipelined-sparse-histogram-validated-artifact-spine"
    )
  val groupedValidatedArtifactSpineIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.grouped-sparse-histogram-validated-artifact-spine"
    )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  private def build(
      identity: ModuleIdentity,
      producer: ModuleContract,
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val histogram = entry("histogram", producer)
    val validator = entry(
      "histogram-validator",
      SparseHuffmanArtifactContracts.histogramRecordValidator(
        symbolBits,
        maxFrameSymbols,
        maxEntries,
        frameIdBits
      )
    )
    val treeBuilder = entry(
      "tree-builder",
      SparseHuffmanArtifactContracts.iterativeTreeBuilder(
        symbolBits,
        maxFrameSymbols,
        maxEntries,
        frameIdBits,
        validateInput = false
      )
    )
    val codebookBuilder = entry(
      "codebook-builder",
      SparseHuffmanArtifactContracts.parentTableCodebook(
        symbolBits,
        maxFrameSymbols,
        maxEntries,
        maxCodeBits,
        frameIdBits,
        validateInput = false
      )
    )
    val nodes = Vector(
      histogram,
      validator,
      treeBuilder,
      codebookBuilder
    )
    val edges = nodes.sliding(2).map { pair =>
      ModuleInstanceEdge(
        pair.head.identity,
        "out",
        pair.last.identity,
        "in"
      )
    }.toVector
    ModuleInstanceGraph.build(identity, nodes, edges)
  }

  def iterativeValidatedArtifactSpine(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] =
    build(
      iterativeValidatedArtifactSpineIdentity,
      SparseHistogramContracts.iterative(
        symbolBits,
        maxFrameSymbols,
        maxEntries,
        frameIdBits
      ),
      symbolBits,
      maxFrameSymbols,
      maxEntries,
      maxCodeBits,
      frameIdBits
    )

  def pipelinedValidatedArtifactSpine(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      useOneHotMatchCommit: Boolean = false
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] =
    build(
      pipelinedValidatedArtifactSpineIdentity,
      SparseHistogramContracts.pipelined(
        symbolBits,
        maxFrameSymbols,
        maxEntries,
        frameIdBits,
        useOneHotMatchCommit
      ),
      symbolBits,
      maxFrameSymbols,
      maxEntries,
      maxCodeBits,
      frameIdBits
    )

  def groupedValidatedArtifactSpine(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      maxCodeBits: Int,
      groupSize: Int,
      frameIdBits: Int = 16
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] =
    build(
      groupedValidatedArtifactSpineIdentity,
      SparseHistogramContracts.grouped(
        symbolBits,
        maxFrameSymbols,
        maxEntries,
        groupSize,
        frameIdBits
      ),
      symbolBits,
      maxFrameSymbols,
      maxEntries,
      maxCodeBits,
      frameIdBits
    )
}
