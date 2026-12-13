/*
 * ReMoZ | manifest | ModuleInstanceGraphSpec
 *
 * - Build a fully native graph only when every physical edge is direct.
 * - Reject a semantically or physically incompatible edge.
 */

package modularhwcomp.manifest.registry

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.ScalarFormatTransportContracts
import modularhwcomp.manifest.schema.ModuleIdentity
import org.scalatest.flatspec.AnyFlatSpec

class ModuleInstanceGraphSpec extends AnyFlatSpec {
  behavior of "ModuleInstanceGraph"

  private val graphIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.transport-round-trip"
  )
  private val binary16Parameters = ParameterSetIdentity.requireValid(
    "format=ieee-binary16,lanes=1"
  )
  private val binary32Parameters = ParameterSetIdentity.requireValid(
    "format=ieee-binary32,lanes=1"
  )

  private def serializer(
      key: String,
      format: ScalarFormat,
      parameters: ParameterSetIdentity
  ): ModuleInstanceEntry = {
    val contract = ScalarFormatTransportContracts.serializer(format)
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireValid(key, contract.identity, parameters),
      contract
    )
  }

  private def parser(
      key: String,
      format: ScalarFormat,
      parameters: ParameterSetIdentity
  ): ModuleInstanceEntry = {
    val contract = ScalarFormatTransportContracts.parser(format)
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireValid(key, contract.identity, parameters),
      contract
    )
  }

  it should "build a fully native graph only when every physical edge is direct" in {
    val source = serializer(
      "source.serializer",
      ScalarFormat.binary16,
      binary16Parameters
    )
    val sink = parser(
      "sink.parser",
      ScalarFormat.binary16,
      binary16Parameters
    )
    val edge = ModuleInstanceEdge(source.identity, "out", sink.identity, "in")

    val graph = ModuleInstanceGraph.build(
      graphIdentity,
      Seq(source, sink),
      Seq(edge)
    ).fold(
      issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )

    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
  }

  it should "reject a semantically or physically incompatible edge" in {
    val source = serializer(
      "source.serializer",
      ScalarFormat.binary16,
      binary16Parameters
    )
    val sink = parser(
      "sink.parser",
      ScalarFormat.binary32,
      binary32Parameters
    )
    val result = ModuleInstanceGraph.build(
      graphIdentity,
      Seq(source, sink),
      Seq(ModuleInstanceEdge(source.identity, "out", sink.identity, "in"))
    )

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" && issue.message.contains("encoded format mismatch")
    )))
  }

  it should "reject hidden fan-in instead of treating a mux as two wires" in {
    val first = serializer(
      "source.first",
      ScalarFormat.binary16,
      binary16Parameters
    )
    val second = serializer(
      "source.second",
      ScalarFormat.binary16,
      binary16Parameters
    )
    val sink = parser(
      "sink.parser",
      ScalarFormat.binary16,
      binary16Parameters
    )
    val result = ModuleInstanceGraph.build(
      graphIdentity,
      Seq(first, second, sink),
      Seq(
        ModuleInstanceEdge(first.identity, "out", sink.identity, "in"),
        ModuleInstanceEdge(second.identity, "out", sink.identity, "in")
      )
    )

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(_.code == "multiple-input-drivers")))
  }

  it should "reject hidden fan-out instead of ignoring ready arbitration" in {
    val source = serializer(
      "source.serializer",
      ScalarFormat.binary16,
      binary16Parameters
    )
    val first = parser(
      "sink.first",
      ScalarFormat.binary16,
      binary16Parameters
    )
    val second = parser(
      "sink.second",
      ScalarFormat.binary16,
      binary16Parameters
    )
    val result = ModuleInstanceGraph.build(
      graphIdentity,
      Seq(source, first, second),
      Seq(
        ModuleInstanceEdge(source.identity, "out", first.identity, "in"),
        ModuleInstanceEdge(source.identity, "out", second.identity, "in")
      )
    )

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(
      _.code == "multiple-output-consumers"
    )))
  }
}
