/*
 * ReMoZ | manifest | SparseMapInstanceGraphs
 *
 * Truthful native graphs for the production SPM1 contributor example.
 * - Methods: forwardInstances, inverseInstances, forwardBody.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Truthful native graphs for the production SPM1 contributor example.
  *
  * The forward and inverse block spines contain only direct physical data
  * connections. Header/body phase control and the byte-stream mux live in the
  * complete codec wrappers and are deliberately not hidden inside a graph edge.
  */
object SparseMapInstanceGraphs {
  final case class ForwardInstances(
      scheduler: ModuleInstanceEntry,
      collector: ModuleInstanceEntry,
      splitter: ModuleInstanceEntry,
      serializer: ModuleInstanceEntry
  ) {
    val entries: Vector[ModuleInstanceEntry] =
      Vector(scheduler, collector, splitter, serializer)
  }

  final case class InverseInstances(
      parser: ModuleInstanceEntry,
      joiner: ModuleInstanceEntry,
      expander: ModuleInstanceEntry
  ) {
    val entries: Vector[ModuleInstanceEntry] = Vector(parser, joiner, expander)
  }

  val forwardBodyIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sparse-map.forward-block-spine"
  )
  val inverseBodyIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sparse-map.inverse-block-spine"
  )
  val codecPairIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sparse-map.complete-codec-pair"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def forwardInstances(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ForwardInstances = ForwardInstances(
    entry(
      "compressor.scheduler",
      BlockOrchestrationContracts.scheduler(format, maxBlockSize)),
    entry(
      "compressor.collector",
      BlockOrchestrationContracts.collector(format, maxBlockSize)),
    entry(
      "compressor.zero-bitmap-splitter",
      ZeroBitmapContracts.splitter(format, maxBlockSize)),
    entry(
      "compressor.block-serializer",
      SparseMapNativeContracts.blockSerializer(format, maxBlockSize)))

  def inverseInstances(
      format: ScalarFormat,
      maxBlockSize: Int
  ): InverseInstances = InverseInstances(
    entry(
      "decompressor.block-parser",
      SparseMapNativeContracts.blockParser(format, maxBlockSize)),
    entry(
      "decompressor.zero-bitmap-joiner",
      ZeroBitmapContracts.joiner(format, maxBlockSize)),
    entry(
      "decompressor.expander",
      BlockOrchestrationContracts.expander(format, maxBlockSize)))

  def forwardBody(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val instances = forwardInstances(format, maxBlockSize)
    ModuleInstanceGraph.build(
      forwardBodyIdentity,
      instances.entries,
      Vector(
        ModuleInstanceEdge(
          instances.scheduler.identity, "out", instances.collector.identity, "in"),
        ModuleInstanceEdge(
          instances.collector.identity, "out", instances.splitter.identity, "in"),
        ModuleInstanceEdge(
          instances.splitter.identity, "out", instances.serializer.identity, "in")
      )
    )
  }

  def inverseBody(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val instances = inverseInstances(format, maxBlockSize)
    ModuleInstanceGraph.build(
      inverseBodyIdentity,
      instances.entries,
      Vector(
        ModuleInstanceEdge(
          instances.parser.identity, "out", instances.joiner.identity, "in"),
        ModuleInstanceEdge(
          instances.joiner.identity, "out", instances.expander.identity, "in")
      )
    )
  }

  /** Exact complete-frame bridge between the production compressor and inverse. */
  def codecPair(
      format: ScalarFormat,
      maxBlockSize: Int,
      busBytes: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val compressor = entry(
      "compressor",
      SparseMapNativeContracts.compressor(format, maxBlockSize, busBytes)
    )
    val decompressor = entry(
      "decompressor",
      SparseMapNativeContracts.decompressor(format, maxBlockSize, busBytes)
    )
    ModuleInstanceGraph.build(
      codecPairIdentity,
      Vector(compressor, decompressor),
      Vector(ModuleInstanceEdge(
        compressor.identity,
        "out",
        decompressor.identity,
        "in"
      ))
    )
  }
}
