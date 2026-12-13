/*
 * ReMoZ | experiments | SignedVarIntHeldOutGraphSpec
 *
 * - Reuse every exact frozen Delta-VarInt completion profile unchanged.
 * - Build a fully native six-node five-edge reciprocal graph.
 */

package modularhwcomp.experiments

import modularhwcomp.manifest._
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.ModuleIdentity
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Proves that the held-out SignedVarInt data path is composed from the exact
  * code-33/bus-4 contracts that were frozen before this path was implemented.
  * The parent-local sign-extension/truncation checks and lifecycle controllers
  * remain explicit specialized glue and are not counted as reusable nodes.
  */
class SignedVarIntHeldOutGraphSpec extends AnyFlatSpec {
  behavior of "held-out SignedVarInt native graph"

  private val format = Some(DeltaVarIntContracts.uleb128FormatIdentity(33))

  private def entry(key: String, contract: modularhwcomp.manifest.schema.ModuleContract) =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  private def buildRoundTrip(): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val zigzagEncoder = entry("forward.zigzag", DeltaVarIntContracts.zigZagEncoder(33))
    val ulebEncoder = entry("forward.uleb", DeltaVarIntContracts.uleb128Encoder(33))
    val packer = entry("forward.packer", BytePackingContracts.packer(4, format))
    val unpacker = entry("inverse.unpacker", BytePackingContracts.unpacker(4, format))
    val ulebDecoder = entry("inverse.uleb", DeltaVarIntContracts.uleb128Decoder(33))
    val zigzagDecoder = entry("inverse.zigzag", DeltaVarIntContracts.zigZagDecoder(33))
    val entries = Vector(
      zigzagEncoder, ulebEncoder, packer, unpacker, ulebDecoder, zigzagDecoder)
    val edges = Vector(
      ModuleInstanceEdge(zigzagEncoder.identity, "out", ulebEncoder.identity, "in"),
      ModuleInstanceEdge(ulebEncoder.identity, "out", packer.identity, "in"),
      ModuleInstanceEdge(packer.identity, "out", unpacker.identity, "in"),
      ModuleInstanceEdge(unpacker.identity, "out", ulebDecoder.identity, "in"),
      ModuleInstanceEdge(ulebDecoder.identity, "out", zigzagDecoder.identity, "in"))
    ModuleInstanceGraph.build(
      ModuleIdentity.requireValid("modularhwcomp.experiment.heldout-signed-varint-round-trip"),
      entries,
      edges)
  }

  it should "reuse every exact frozen Delta-VarInt completion profile unchanged" in {
    val registry = DeltaVarIntCompletionPublicationBindings.registry.fold(
      issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
      identity)
    assert(registry.size == 6)
    assert(registry.sourceTypes == Vector(
      "BytePacker", "ByteUnpacker", "Uleb128Decoder", "Uleb128Encoder",
      "ZigZagDecoder", "ZigZagEncoder"))
    assert(registry.bindings.forall(_.profileId == "sint32_code33_bus4"))
    assert(registry.bindings.forall(_.usage == "connected-codec-internal"))
  }

  it should "build a fully native six-node five-edge reciprocal graph" in {
    val graph = buildRoundTrip().fold(
      issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
      identity)
    assert(graph.nodeCount == 6)
    assert(graph.edgeCount == 5)
    assert(graph.nativeNodeCount == 6)
    assert(graph.isFullyNative)
  }

  it should "preserve the width-specific ULEB grammar through the byte bridge" in {
    val graph = buildRoundTrip().toOption.get
    val byKey = graph.registry.identities.map(id => id.instanceKey -> id).toMap
    val packer = graph.registry.entry(byKey("forward.packer")).get.contract
    val unpacker = graph.registry.entry(byKey("inverse.unpacker")).get.contract
    assert(packer.outputs.head.payload == unpacker.inputs.head.payload)
    assert(packer.elaborationParameters.map(p => p.name -> p.value).toMap.apply("format") ==
      "modularhwcomp.format.uleb128.uint-33")
    assert(unpacker.elaborationParameters.map(p => p.name -> p.value).toMap.apply("format") ==
      "modularhwcomp.format.uleb128.uint-33")
  }

  it should "reject an equal-width bridge that erases the ULEB grammar" in {
    val packer = entry("bad.packer", BytePackingContracts.packer(4, format))
    val rawUnpacker = entry("bad.unpacker", BytePackingContracts.unpacker(4, None))
    val result = ModuleInstanceGraph.build(
      ModuleIdentity.requireValid("modularhwcomp.experiment.heldout-signed-varint-bad-bridge"),
      Vector(packer, rawUnpacker),
      Vector(ModuleInstanceEdge(packer.identity, "out", rawUnpacker.identity, "in")))
    assert(result.isLeft)
    assert(result.left.toOption.get.exists(_.code == "invalid-edge"))
  }
}
