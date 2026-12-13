/*
 * ReMoZ | manifest | FloatingBlockStatisticsInstanceGraphs
 *
 * Native collector-to-statistics graph used by floating block codecs.
 * - Method: collectorScan.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.ModuleIdentity

/**
  * Native collector-to-statistics graph used by floating block codecs.
  *
  * The graph proves that the generic collector's SampleBlock output connects
  * directly to floating min/max without a representation-changing adapter.
  */
object FloatingBlockStatisticsInstanceGraphs {
  val collectorScanIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.floating-block-collector-min-max"
  )

  private def entry(
      key: String,
      contract: modularhwcomp.manifest.schema.ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  def collectorScan(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val collector = entry(
      "collector",
      BlockOrchestrationContracts.collector(format, maxBlockSize)
    )
    val minMax = entry(
      "min-max",
      FloatingBlockStatisticsContracts.sequentialMinMax(
        format, maxBlockSize)
    )
    ModuleInstanceGraph.build(
      collectorScanIdentity,
      Vector(collector, minMax),
      Vector(ModuleInstanceEdge(
        collector.identity, "out", minMax.identity, "in"))
    )
  }
}
