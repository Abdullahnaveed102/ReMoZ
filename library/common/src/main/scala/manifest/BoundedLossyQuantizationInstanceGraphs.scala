/*
 * ReMoZ | manifest | BoundedLossyQuantizationInstanceGraphs
 *
 * Strict native data-edge graphs for the selected unsigned bounded-lossy quantization
 * profiles.
 * - Methods: roundedStepRoundTrip, zeroAnchorFixedWidthPacking, zeroAnchorRoundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Strict native data-edge graphs for the selected unsigned bounded-lossy
  * quantization profiles.
  *
  * These graphs intentionally omit configuration edges. The rounded-step pair
  * must receive the same external frame ID and nonzero UInt32 step. Zero-anchor
  * wrapper pairs must receive the same external frame ID and E; each wrapper
  * derives 2E+1 internally. No implicit configuration fork is claimed here.
  */
object BoundedLossyQuantizationInstanceGraphs {
  val roundedStepGraphIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.rounded-block-step-data-round-trip"
  )
  val zeroAnchorPackingGraphIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.zero-anchor-fixed-width-packing-data-path"
    )
  val zeroAnchorRoundTripGraphIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.zero-anchor-block-data-round-trip"
    )
  val zeroAnchorFixedWidthInverseGraphIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.zero-anchor-fixed-width-inverse-data-path"
    )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Unsigned block collection, exact min/max analysis, rounded-step coding,
    * matching saturated reconstruction, and scalar expansion.
    *
    * Only the four complete Decoupled block-data connections are declared.
    * The quantizer and dequantizer configuration ports remain external and
    * must be driven with matching frame IDs and quantization steps.
    */
  def roundedStepRoundTrip(
      format: ScalarFormat,
      maxBlockSize: Int,
      quantizerParallelLanes: Int = 8,
      dequantizerParallelLanes: Int = 8
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val collector = entry(
      "collector",
      BlockOrchestrationContracts.collector(format, maxBlockSize)
    )
    val minMax = entry(
      "min-max",
      ExactBlockBitPackingContracts.sequentialBlockMinMax(format, maxBlockSize)
    )
    val quantizer = entry(
      "rounded-step-quantizer",
      BoundedLossyQuantizationContracts.parallelIterativeBlockStepQuantizer(
        format,
        maxBlockSize,
        parallelLanes = quantizerParallelLanes,
        zeroWidthForAllZeroCodes = false
      )
    )
    val dequantizer = entry(
      "rounded-step-dequantizer",
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
        format,
        maxBlockSize,
        parallelLanes = dequantizerParallelLanes,
        profile = BoundedLossyQuantizationContracts.RoundedBlockMinimumStep
      )
    )
    val expander = entry(
      "expander",
      BlockOrchestrationContracts.expander(format, maxBlockSize)
    )

    val entries = Vector(collector, minMax, quantizer, dequantizer, expander)
    val edges = entries.sliding(2).map { pair =>
      ModuleInstanceEdge(pair.head.identity, "out", pair.last.identity, "in")
    }.toVector

    ModuleInstanceGraph.build(roundedStepGraphIdentity, entries, edges)
  }

  /**
    * Unsigned block collection, QSM zero-anchor quantization, and ordinary
    * all-lanes LSB-first fixed-width packing.
    *
    * The AbsoluteErrorConfig input remains external. This graph does not hide
    * QSM candidate retention, bitmap compaction, or raw/dense/sparse selection.
    */
  def zeroAnchorFixedWidthPacking(
      format: ScalarFormat,
      maxBlockSize: Int,
      parallelLanes: Int = 8
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val collector = entry(
      "collector",
      BlockOrchestrationContracts.collector(format, maxBlockSize)
    )
    val quantizer = entry(
      "zero-anchor-quantizer",
      BoundedLossyQuantizationContracts.zeroAnchorBlockQuantizer(
        format,
        maxBlockSize,
        parallelLanes
      )
    )
    val packer = entry(
      "fixed-width-packer",
      ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(
        format,
        maxBlockSize,
        codeMeaning =
          ExactBlockBitPackingContracts.zeroAnchorAbsoluteErrorIndexMeaning,
        baseMeaning = ExactBlockBitPackingContracts.zeroAnchorBaseMeaning
      )
    )

    ModuleInstanceGraph.build(
      zeroAnchorPackingGraphIdentity,
      Vector(collector, quantizer, packer),
      Vector(
        ModuleInstanceEdge(collector.identity, "out", quantizer.identity, "in"),
        ModuleInstanceEdge(quantizer.identity, "out", packer.identity, "in")
      )
    )
  }

  /**
    * Bounded zero-anchor data round trip with the E-to-(2E+1) derivation
    * exposed by the reciprocal quantizer/dequantizer wrappers.
    *
    * Both configuration ports remain external and must receive the same frame
    * ID and E. The graph models only the three direct block-data edges.
    */
  def zeroAnchorRoundTrip(
      format: ScalarFormat,
      maxBlockSize: Int,
      quantizerParallelLanes: Int = 8,
      dequantizerParallelLanes: Int = 8
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val collector = entry(
      "collector",
      BlockOrchestrationContracts.collector(format, maxBlockSize)
    )
    val quantizer = entry(
      "zero-anchor-quantizer",
      BoundedLossyQuantizationContracts.zeroAnchorBlockQuantizer(
        format, maxBlockSize, quantizerParallelLanes
      )
    )
    val dequantizer = entry(
      "zero-anchor-dequantizer",
      BoundedLossyQuantizationContracts.zeroAnchorBlockDequantizer(
        format, maxBlockSize, dequantizerParallelLanes
      )
    )
    val expander = entry(
      "expander",
      BlockOrchestrationContracts.expander(format, maxBlockSize)
    )
    val entries = Vector(collector, quantizer, dequantizer, expander)
    val edges = entries.sliding(2).map { pair =>
      ModuleInstanceEdge(pair.head.identity, "out", pair.last.identity, "in")
    }.toVector

    ModuleInstanceGraph.build(zeroAnchorRoundTripGraphIdentity, entries, edges)
  }

  /**
    * Ordinary all-lanes fixed-width inverse for zero-anchor indices.
    *
    * This excludes QSM raw bypass, sparse joining, candidate selection, parser
    * records, and metadata-restoration adapters. The external E is converted
    * to 2E+1 only inside the native dequantizer wrapper.
    */
  def zeroAnchorFixedWidthInverse(
      format: ScalarFormat,
      maxBlockSize: Int,
      parallelLanes: Int = 8
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val unpacker = entry(
      "fixed-width-unpacker",
      ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
        format,
        maxBlockSize,
        leadingZeroLane = false,
        codeMeaning =
          ExactBlockBitPackingContracts.zeroAnchorAbsoluteErrorIndexMeaning,
        baseMeaning = ExactBlockBitPackingContracts.zeroAnchorBaseMeaning
      )
    )
    val dequantizer = entry(
      "zero-anchor-dequantizer",
      BoundedLossyQuantizationContracts.zeroAnchorBlockDequantizer(
        format, maxBlockSize, parallelLanes
      )
    )
    val expander = entry(
      "expander",
      BlockOrchestrationContracts.expander(format, maxBlockSize)
    )
    val entries = Vector(unpacker, dequantizer, expander)
    val edges = entries.sliding(2).map { pair =>
      ModuleInstanceEdge(pair.head.identity, "out", pair.last.identity, "in")
    }.toVector

    ModuleInstanceGraph.build(
      zeroAnchorFixedWidthInverseGraphIdentity, entries, edges
    )
  }
}
