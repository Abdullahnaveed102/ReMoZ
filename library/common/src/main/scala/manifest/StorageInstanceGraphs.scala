/*
 * ReMoZ | manifest | StorageInstanceGraphs
 *
 * Native data-edge graphs that exercise the reusable storage contracts.
 * - Method: fixedInt32ScalarFifoRoundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native data-edge graphs that exercise the reusable storage contracts. */
object StorageInstanceGraphs {
  val fixedInt32ScalarFifoRoundTripIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.fixed-int32-scalar-fifo-round-trip"
    )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Exact valid-input data path from little-endian bytes through scalar storage
    * and back to little-endian bytes.
    *
    * The parent must deliver equal runtime item-count commands to parser and
    * serializer, coordinate their command acceptance and reset, and retain all
    * busy/error handling. Those two configuration inputs, their status outputs,
    * and FIFO occupancy remain external. This graph proves direct data-edge
    * compatibility; it is not a complete fault-recovering parent controller.
    */
  def fixedInt32ScalarFifoRoundTrip(
      maxItems: Int,
      frameIdBits: Int = 16,
      fifoEntries: Int = 64,
      responseDepth: Int = 3,
      useExplicitBlockRam: Boolean = false
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val parser = entry(
      "parser",
      FixedInt32TransportContracts.parser(maxItems, frameIdBits)
    )
    val fifo = entry(
      "scalar-fifo",
      StorageContracts.synchronousScalarFifo(
        format = FixedInt32TransportContracts.bitPatternFormat,
        boundary = modularhwcomp.manifest.schema.BoundarySemantics.Frame,
        entries = fifoEntries,
        responseDepth = responseDepth,
        useExplicitBlockRam = useExplicitBlockRam
      )
    )
    val serializer = entry(
      "serializer",
      FixedInt32TransportContracts.serializer(maxItems, frameIdBits)
    )

    ModuleInstanceGraph.build(
      fixedInt32ScalarFifoRoundTripIdentity,
      Vector(parser, fifo, serializer),
      Vector(
        ModuleInstanceEdge(parser.identity, "out", fifo.identity, "enq"),
        ModuleInstanceEdge(fifo.identity, "deq", serializer.identity, "in")
      )
    )
  }
}
