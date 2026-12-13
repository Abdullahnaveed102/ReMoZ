/*
 * ReMoZ | manifest | SzxInstanceGraphs
 *
 * Truthful native data graphs for the selected UInt16 ZXI1 contributor case.
 * - Methods: forwardBody, inverseBody, codecPair.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Truthful native data graphs for the selected UInt16 ZXI1 contributor case.
  *
  * Header/body muxing, configuration fan-out, parser handoff, lifecycle, and
  * error recovery remain explicit parent responsibilities. Only physical
  * ReadyValid data edges that appear in the production wrappers are listed.
  */
object SzxInstanceGraphs {
  val forwardBodyIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx.forward-block-spine"
  )
  val inverseBodyIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx.inverse-block-spine"
  )
  val codecPairIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx.complete-codec-pair"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def forwardBody(
      format: ScalarFormat,
      maxBlockSize: Int,
      quantizerParallelLanes: Int = 8
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val scheduler = entry(
      "compressor.scheduler",
      BlockOrchestrationContracts.scheduler(format, maxBlockSize)
    )
    val collector = entry(
      "compressor.collector",
      BlockOrchestrationContracts.collector(format, maxBlockSize)
    )
    val minMax = entry(
      "compressor.min-max",
      ExactBlockBitPackingContracts.sequentialBlockMinMax(
        format, maxBlockSize)
    )
    val quantizer = entry(
      "compressor.rounded-step-quantizer",
      BoundedLossyQuantizationContracts.parallelIterativeBlockStepQuantizer(
        format,
        maxBlockSize,
        parallelLanes = quantizerParallelLanes,
        zeroWidthForAllZeroCodes = false
      )
    )
    val serializer = entry(
      "compressor.offset-block-serializer",
      SzxNativeContracts.offsetBlockSerializer(format, maxBlockSize)
    )
    val entries = Vector(
      scheduler, collector, minMax, quantizer, serializer)
    val edges = entries.sliding(2).map { pair =>
      ModuleInstanceEdge(
        pair.head.identity, "out", pair.last.identity, "in")
    }.toVector
    ModuleInstanceGraph.build(forwardBodyIdentity, entries, edges)
  }

  def inverseBody(
      format: ScalarFormat,
      maxBlockSize: Int,
      dequantizerParallelLanes: Int = 8
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val profile = BoundedLossyQuantizationContracts.RoundedBlockMinimumStep
    val parser = entry(
      "decompressor.block-parser",
      SzxNativeContracts.blockParser(format, maxBlockSize)
    )
    val unpacker = entry(
      "decompressor.fixed-width-unpacker",
      ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
        format,
        maxBlockSize,
        leadingZeroLane = false,
        codeMeaning = profile.codeMeaning,
        baseMeaning = profile.baseMeaning
      )
    )
    val dequantizer = entry(
      "decompressor.rounded-step-dequantizer",
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
        format,
        maxBlockSize,
        parallelLanes = dequantizerParallelLanes,
        profile = profile
      )
    )
    val expander = entry(
      "decompressor.expander",
      BlockOrchestrationContracts.expander(format, maxBlockSize)
    )
    val entries = Vector(parser, unpacker, dequantizer, expander)
    val edges = entries.sliding(2).map { pair =>
      ModuleInstanceEdge(
        pair.head.identity, "out", pair.last.identity, "in")
    }.toVector
    ModuleInstanceGraph.build(inverseBodyIdentity, entries, edges)
  }

  def codecPair(
      format: ScalarFormat,
      maxBlockSize: Int,
      busBytes: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val compressor = entry(
      "compressor",
      SzxNativeContracts.compressor(format, maxBlockSize, busBytes)
    )
    val decompressor = entry(
      "decompressor",
      SzxNativeContracts.decompressor(format, maxBlockSize, busBytes)
    )
    ModuleInstanceGraph.build(
      codecPairIdentity,
      Vector(compressor, decompressor),
      Vector(ModuleInstanceEdge(
        compressor.identity, "out", decompressor.identity, "in"))
    )
  }
}
