/*
 * ReMoZ | manifest | ExactBlockBitPackingInstanceGraphs
 *
 * Native declared data path for exact minimum-offset fixed-width packing.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native declared data path for exact minimum-offset fixed-width packing. */
object ExactBlockBitPackingInstanceGraphs {
  val graphIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.graph.exact-block-bit-packing"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Builds the eight-node linear block transform between the existing native
    * collector and expander. Only real Decoupled data connections are edges;
    * configuration and status ports do not exist on these six RTL primitives.
    */
  def roundTrip(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val collector = entry(
      "collector",
      BlockOrchestrationContracts.collector(format, maxBlockSize)
    )
    val minMax = entry(
      "min-max",
      ExactBlockBitPackingContracts.sequentialBlockMinMax(format, maxBlockSize)
    )
    val bitWidth = entry(
      "bit-width",
      ExactBlockBitPackingContracts.bitWidthDetector(format, maxBlockSize)
    )
    val offsetEncoder = entry(
      "offset-encoder",
      ExactBlockBitPackingContracts.blockOffsetEncoder(format, maxBlockSize)
    )
    val packer = entry(
      "packer",
      ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(
        format, maxBlockSize
      )
    )
    val unpacker = entry(
      "unpacker",
      ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
        format, maxBlockSize, leadingZeroLane = false
      )
    )
    val offsetDecoder = entry(
      "offset-decoder",
      ExactBlockBitPackingContracts.blockOffsetDecoder(format, maxBlockSize)
    )
    val expander = entry(
      "expander",
      BlockOrchestrationContracts.expander(format, maxBlockSize)
    )

    val entries = Vector(
      collector,
      minMax,
      bitWidth,
      offsetEncoder,
      packer,
      unpacker,
      offsetDecoder,
      expander
    )
    val edges = entries.sliding(2).map { pair =>
      ModuleInstanceEdge(pair.head.identity, "out", pair.last.identity, "in")
    }.toVector

    ModuleInstanceGraph.build(graphIdentity, entries, edges)
  }
}
