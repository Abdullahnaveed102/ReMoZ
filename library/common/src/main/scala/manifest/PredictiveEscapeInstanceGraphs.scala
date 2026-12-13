/*
 * ReMoZ | manifest | PredictiveEscapeInstanceGraphs
 *
 * Native complete-boundary graph for the production addressed PEH1 pair.
 * - Method: codecPair.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Native complete-boundary graph for the production addressed PEH1 pair.
  *
  * PEH has several separately proven generic subsystem graphs, but its adaptive
  * raw/fixed/Huffman selection uses parent scheduling and fan-out rather than a
  * fictitious linear chain. Therefore this graph claims only the direct typed
  * file edge between the complete compressor and inverse.
  */
object PredictiveEscapeInstanceGraphs {
  val codecPairIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.predictive-escape-huffman.complete-codec-pair"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def codecPair(
      format: ScalarFormat,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      busBytes: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val compressor = entry(
      "compressor",
      PredictiveEscapeNativeContracts.compressor(
        format, maxFrameSamples, maxCodeEntries, maxCodeBits, busBytes)
    )
    val decompressor = entry(
      "decompressor",
      PredictiveEscapeNativeContracts.decompressor(
        format, maxFrameSamples, maxCodeEntries, maxCodeBits, busBytes)
    )
    ModuleInstanceGraph.build(
      codecPairIdentity,
      Vector(compressor, decompressor),
      Vector(
        ModuleInstanceEdge(
          compressor.identity,
          "out",
          decompressor.identity,
          "in"
        )
      )
    )
  }
}
