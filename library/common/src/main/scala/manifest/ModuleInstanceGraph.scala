/*
 * ReMoZ | manifest | ModuleInstanceGraph
 *
 * A typed graph of declared connections between elaborated module instances.
 * - Methods: nodeCount, edgeCount, nativeNodeCount.
 */

package modularhwcomp.manifest.registry

import modularhwcomp.manifest.schema.ModuleIdentity

/** One physical ready/valid connection between two elaborated module ports. */
final case class ModuleInstanceEdge(
    producer: ModuleInstanceIdentity,
    outputName: String,
    consumer: ModuleInstanceIdentity,
    inputName: String
) {
  require(outputName != null && outputName.nonEmpty, "edge output name cannot be empty")
  require(inputName != null && inputName.nonEmpty, "edge input name cannot be empty")
}

final case class ModuleInstanceGraphIssue(code: String, message: String) {
  require(code.nonEmpty)
  require(message.nonEmpty)
}

/**
  * A typed graph of declared connections between elaborated module instances.
  *
  * It validates every declared edge but does not claim that every contract
  * port is connected. The graph records only direct physical connections.
  * Arbitration, muxing,
  * protocol conversion, width conversion, and datatype conversion must appear
  * as explicit nodes rather than being hidden in an edge. A node may still be
  * backed by a legacy manifest during migration; `isFullyNative` makes that
  * evidence boundary machine-readable.
  */
final class ModuleInstanceGraph private (
    val identity: ModuleIdentity,
    val registry: ModuleInstanceRegistry,
    val edges: Vector[ModuleInstanceEdge]
) {
  def nodeCount: Int = registry.size
  def edgeCount: Int = edges.size

  def nativeNodeCount: Int = registry.identities.count { instance =>
    registry.entry(instance).exists(_.contract.legacy.isEmpty)
  }

  def legacyNodeCount: Int = nodeCount - nativeNodeCount
  def isFullyNative: Boolean = legacyNodeCount == 0
}

object ModuleInstanceGraph {
  /**
    * Builds a graph and validates every declared edge with the instantiated
    * contracts. All errors are returned together so a contributor can repair a
    * graph in one pass.
    */
  def build(
      identity: ModuleIdentity,
      entries: Seq[ModuleInstanceEntry],
      edges: Seq[ModuleInstanceEdge]
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    ModuleInstanceRegistry.build(entries) match {
      case Left(registryIssues) =>
        Left(registryIssues.map(issue => ModuleInstanceGraphIssue(
          s"instance-${issue.code}",
          issue.message
        )))

      case Right(registry) =>
        val issues = Vector.newBuilder[ModuleInstanceGraphIssue]
        val edgeVector = edges.toVector

        edgeVector.groupBy(edge => (
          edge.producer,
          edge.outputName,
          edge.consumer,
          edge.inputName
        )).foreach { case ((producer, outputName, consumer, inputName), duplicates) =>
          if (duplicates.size > 1)
            issues += ModuleInstanceGraphIssue(
              "duplicate-edge",
              s"edge ${producer.instanceKey}.$outputName -> " +
                s"${consumer.instanceKey}.$inputName is declared ${duplicates.size} times"
            )
        }

        edgeVector.groupBy(edge => (edge.consumer, edge.inputName)).foreach {
          case ((consumer, inputName), drivers) if drivers.size > 1 =>
            issues += ModuleInstanceGraphIssue(
              "multiple-input-drivers",
              s"${consumer.instanceKey}.$inputName has ${drivers.size} direct drivers; " +
                "insert an explicit arbitration or mux node"
            )
          case _ =>
        }

        edgeVector.groupBy(edge => (edge.producer, edge.outputName)).foreach {
          case ((producer, outputName), consumers) if consumers.size > 1 =>
            issues += ModuleInstanceGraphIssue(
              "multiple-output-consumers",
              s"${producer.instanceKey}.$outputName has ${consumers.size} direct consumers; " +
                "insert an explicit fork, broadcast, or router node"
            )
          case _ =>
        }

        edgeVector.foreach { edge =>
          registry.connect(
            edge.producer,
            edge.outputName,
            edge.consumer,
            edge.inputName
          ).left.foreach { message =>
            issues += ModuleInstanceGraphIssue(
              "invalid-edge",
              s"${edge.producer.instanceKey}.${edge.outputName} -> " +
                s"${edge.consumer.instanceKey}.${edge.inputName}: $message"
            )
          }
        }

        val allIssues = issues.result()
        if (allIssues.nonEmpty) Left(allIssues)
        else Right(new ModuleInstanceGraph(identity, registry, edgeVector))
    }
  }
}
