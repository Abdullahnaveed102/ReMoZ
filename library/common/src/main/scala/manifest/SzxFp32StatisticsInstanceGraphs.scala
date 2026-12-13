/*
 * ReMoZ | manifest | SzxFp32StatisticsInstanceGraphs
 *
 * Fully native direct-edge graph for the upstream-aligned SZx FP32 statistics spine.
 * - Methods: spine, spineWithPrecision.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Fully native direct-edge graph for the upstream-aligned SZx FP32 statistics
  * spine. No representation, width, capacity, or protocol conversion is hidden
  * between the reusable collector/min-max stages and the family stages.
  */
object SzxFp32StatisticsInstanceGraphs {
  val spineIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx-binary32-block-statistics-spine"
  )
  val precisionSpineIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx-binary32-block-precision-spine"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  def spine(
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val collector = entry(
      "collector",
      BlockOrchestrationContracts.collector(
        ScalarFormat.binary32, maxBlockSize)
    )
    val minMax = entry(
      "min-max",
      FloatingBlockStatisticsContracts.sequentialMinMax(
        ScalarFormat.binary32, maxBlockSize)
    )
    val radius = entry(
      "radius",
      SzxFp32StatisticsContracts.radius(maxBlockSize)
    )
    val median = entry(
      "median",
      SzxFp32StatisticsContracts.median(maxBlockSize)
    )

    ModuleInstanceGraph.build(
      spineIdentity,
      Vector(collector, minMax, radius, median),
      Vector(
        ModuleInstanceEdge(
          collector.identity, "out", minMax.identity, "in"),
        ModuleInstanceEdge(
          minMax.identity, "out", radius.identity, "in"),
        ModuleInstanceEdge(
          radius.identity, "out", median.identity, "in")
      )
    )
  }

  /** Direct native graph through the upstream constant/precision decision. */
  def spineWithPrecision(
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val collector = entry(
      "collector",
      BlockOrchestrationContracts.collector(
        ScalarFormat.binary32, maxBlockSize)
    )
    val minMax = entry(
      "min-max",
      FloatingBlockStatisticsContracts.sequentialMinMax(
        ScalarFormat.binary32, maxBlockSize)
    )
    val radius = entry(
      "radius",
      SzxFp32StatisticsContracts.radius(maxBlockSize)
    )
    val median = entry(
      "median",
      SzxFp32StatisticsContracts.median(maxBlockSize)
    )
    val precision = entry(
      "precision",
      SzxFp32PrecisionSelectorContracts.service(maxBlockSize)
    )
    ModuleInstanceGraph.build(
      precisionSpineIdentity,
      Vector(collector, minMax, radius, median, precision),
      Vector(
        ModuleInstanceEdge(
          collector.identity, "out", minMax.identity, "in"),
        ModuleInstanceEdge(
          minMax.identity, "out", radius.identity, "in"),
        ModuleInstanceEdge(
          radius.identity, "out", median.identity, "in"),
        ModuleInstanceEdge(
          median.identity, "out", precision.identity, "in")
      )
    )
  }
}
