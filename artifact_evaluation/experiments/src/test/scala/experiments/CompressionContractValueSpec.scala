/*
 * ReMoZ | experiments | CompressionContractValueSpec
 *
 * - Reject four equal-shape compression-semantic mistakes.
 * - Reject the same four mistakes as declared graph edges.
 */

package modularhwcomp.experiments

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest._
import modularhwcomp.manifest.registry.{
  ModuleInstanceEdge,
  ModuleInstanceEntry,
  ModuleInstanceGraph,
  ModuleInstanceGraphIssue,
  ModuleInstanceIdentity
}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

private object CompressionContractValueSpec {
  final case class Witness(
      id: String,
      dimension: String,
      physicalShape: String,
      source: PortContract,
      invalidSink: PortContract,
      legalSink: PortContract,
      expectedKind: String,
      expectedReason: String)
}

/**
  * Reviewer-facing contract-value experiment built from production contracts.
  *
  * Each negative keeps the physical lane shape unchanged while changing one
  * compression meaning that ordinary width checking cannot see.  The suite
  * also builds legal direct, explicit-adapter, and explicit-format-binding
  * controls.  Result markers are consumed by the deterministic evaluation
  * builder; they are evidence about declared edges, not an automatic proof of
  * every Chisel wire or of runtime liveness.
  */
class CompressionContractValueSpec extends AnyFlatSpec {
  import CompressionContractValueSpec.Witness

  behavior of "compression-specific native contract discrimination"

  private val u16 = ScalarFormat.UInt(16)
  private val scheduler = BlockOrchestrationContracts.scheduler(u16, 64)
  private val collector = BlockOrchestrationContracts.collector(u16, 64)

  private val denseStore = DenseSideFrameStorageContracts.frameStoreAddressed(
    denseBits = 16,
    sideBits = 32,
    maxDenseItems = 256,
    maxSideItems = 255,
    frameIdBits = 16,
    metadataBits = 256,
    sideSentinel = Some(0))
  private val denseReplay = DenseSideAddressedSymbolReplayContracts.replay(
    symbolBits = 16,
    sideBits = 32,
    maxFrameItems = 256,
    maxSideItems = 255,
    frameIdBits = 16,
    metadataBits = 256,
    sideSentinel = Some(0))
  // 254 and 255 both use eight physical side-count/address bits.  Their
  // semantic capacity nevertheless differs and must not connect directly.
  private val shortDenseReplay = DenseSideAddressedSymbolReplayContracts.replay(
    symbolBits = 16,
    sideBits = 32,
    maxFrameItems = 256,
    maxSideItems = 254,
    frameIdBits = 16,
    metadataBits = 256,
    sideSentinel = Some(0))

  private def input(contract: ModuleContract, name: String = "in"): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name"))

  private def output(contract: ModuleContract, name: String = "out"): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name"))

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  private def kind(result: TypeCompatibility): String = result match {
    case TypeCompatibility.Direct => "direct"
    case _: TypeCompatibility.ExplicitAdapterRequired =>
      "explicit-adapter-required"
    case _: TypeCompatibility.Incompatible => "incompatible"
  }

  private def reason(result: TypeCompatibility): String = result match {
    case TypeCompatibility.Direct => "none"
    case TypeCompatibility.ExplicitAdapterRequired(message) => message
    case TypeCompatibility.Incompatible(message) => message
  }

  private val schedulerOut = output(scheduler)
  private val collectorIn = input(collector)
  private val badFrameCollectorIn = collectorIn.copy(
    semantics = collectorIn.semantics.copy(
      boundary = BoundarySemantics.Frame))

  private val storeDescriptor = output(denseStore, "descriptor")
  private val replayDescriptor = input(denseReplay, "descriptor")
  private val shortReplayDescriptor = input(shortDenseReplay, "descriptor")

  private val sperrBytes = output(SperrFp32StreamFramingContracts.assembler)
  private val zstdBytesIn = input(ZstdCompressedBackendContracts.decoder)
  private val zstdBytesOut = output(ZstdCompressedBackendContracts.encoder)

  private val denseRead = output(denseReplay, "dense_read")
  private val denseReadSink = input(denseStore, "dense_read")
  private val sideReadSink = input(denseStore, "side_read")

  private val witnesses = Vector(
    Witness(
      "framing-boundary",
      "framing",
      "same UInt16 annotated-block record; block versus frame ownership",
      schedulerOut,
      badFrameCollectorIn,
      collectorIn,
      "explicit-adapter-required",
      "transfer, boundary, or ordering semantics"),
    Witness(
      "side-stream-cardinality",
      "side-stream-cardinality",
      "same descriptor fields and 8-bit side count; capacity 255 versus 254",
      storeDescriptor,
      shortReplayDescriptor,
      replayDescriptor,
      "incompatible",
      "record parameter mismatch"),
    Witness(
      "encoded-format-identity",
      "encoded-format-identity",
      "same one-byte framed ready/valid lane; SPERR versus RFC 8878",
      sperrBytes,
      zstdBytesIn,
      input(SperrFp32StreamFramingContracts.parser),
      "incompatible",
      "encoded format mismatch"),
    Witness(
      "addressed-transaction-owner",
      "transaction-ownership",
      "same 8-bit addressed request shape; dense owner versus side owner",
      denseRead,
      sideReadSink,
      denseReadSink,
      "incompatible",
      "record schema mismatch"))

  it should "reject four equal-shape compression-semantic mistakes" in {
    witnesses.foreach { witness =>
      val invalid = TypeCompatibility.ports(
        witness.source, witness.invalidSink)
      val control = TypeCompatibility.ports(
        witness.source, witness.legalSink)
      assert(kind(invalid) == witness.expectedKind, s"${witness.id}: $invalid")
      assert(reason(invalid).contains(witness.expectedReason),
        s"${witness.id}: ${reason(invalid)}")
      assert(control == TypeCompatibility.Direct,
        s"${witness.id} legal control was $control")
      println(
        "CONTRACT_VALUE_RESULT" +
          s"|case=${witness.id}" +
          s"|dimension=${witness.dimension}" +
          s"|physical_shape=${witness.physicalShape}" +
          s"|invalid_kind=${kind(invalid)}" +
          s"|invalid_reason=${reason(invalid)}" +
          s"|control_kind=${kind(control)}")
    }
  }

  private def invalidGraph(
      graphId: String,
      producerKey: String,
      producer: ModuleContract,
      outputName: String,
      consumerKey: String,
      consumer: ModuleContract,
      inputName: String): Vector[ModuleInstanceGraphIssue] =
    ModuleInstanceGraph.build(
      ModuleIdentity.requireValid(s"modularhwcomp.experiment.$graphId"),
      Vector(entry(producerKey, producer), entry(consumerKey, consumer)),
      Vector(ModuleInstanceEdge(
        entry(producerKey, producer).identity,
        outputName,
        entry(consumerKey, consumer).identity,
        inputName))).left.toOption.getOrElse(
      fail(s"$graphId unexpectedly built"))

  it should "reject the same four mistakes as declared graph edges" in {
    val badCollector = collector.copy(ports = collector.ports.map {
      case port if port.direction == PortDirection.Input && port.name == "in" =>
        badFrameCollectorIn
      case port => port
    })
    val graphs = Vector(
      "framing-boundary" -> invalidGraph(
        "bad-framing", "scheduler", scheduler, "out",
        "collector", badCollector, "in"),
      "side-stream-cardinality" -> invalidGraph(
        "bad-cardinality", "store", denseStore, "descriptor",
        "replay", shortDenseReplay, "descriptor"),
      "encoded-format-identity" -> invalidGraph(
        "bad-format", "sperr", SperrFp32StreamFramingContracts.assembler,
        "out", "zstd", ZstdCompressedBackendContracts.decoder, "in"),
      "addressed-transaction-owner" -> invalidGraph(
        "bad-owner", "replay", denseReplay, "dense_read",
        "store", denseStore, "side_read"))

    graphs.foreach { case (caseId, issues) =>
      assert(issues.exists(_.code == "invalid-edge"),
        s"$caseId did not produce invalid-edge: $issues")
      println(
        "CONTRACT_VALUE_GRAPH_REJECTION" +
          s"|case=$caseId" +
          s"|issues=${issues.size}" +
          s"|reason=${issues.map(_.message).mkString("; ")}")
    }
  }

  private def requireGraph(
      name: String,
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(s"$name: " + issues.map(_.message).mkString("; ")),
    identity)

  private def reportControl(name: String, graph: ModuleInstanceGraph): Unit = {
    assert(graph.isFullyNative)
    println(
      "CONTRACT_VALUE_CONTROL" +
        s"|control=$name" +
        s"|nodes=${graph.nodeCount}" +
        s"|edges=${graph.edgeCount}" +
        "|outcome=direct")
  }

  it should "build legal direct production-contract controls" in {
    reportControl(
      "spm-block-spine",
      requireGraph("spm-block-spine",
        SparseMapInstanceGraphs.forwardBody(u16, 64)))
    reportControl(
      "dense-side-addressed-store-replay",
      requireGraph("dense-side-addressed-store-replay",
        DenseSideAddressedSymbolReplayInstanceGraphs.checkedStoreReplay(
          symbolBits = 16,
          sideBits = 32,
          maxFrameItems = 256,
          maxSideItems = 255,
          frameIdBits = 16,
          metadataBits = 256,
          sideSentinel = Some(0))))
    reportControl(
      "zstd-compressed-roundtrip",
      requireGraph("zstd-compressed-roundtrip",
        ZstdCompressedBackendInstanceGraphs.roundTrip()))
    reportControl(
      "sperr-format-roundtrip",
      requireGraph("sperr-format-roundtrip",
        SperrFp32StreamFramingContracts.roundTrip))
  }

  it should "accept explicit adapter and raw-format-binding controls" in {
    reportControl(
      "framed-code-sample-adapter-roundtrip",
      requireGraph("framed-code-sample-adapter-roundtrip",
        SelectedAdapterInstanceGraphs.framedCodeSampleRoundTrip(
          ScalarFormat.binary32)))

    val rawFormat = SperrFp32StreamFramingContracts.formatIdentity
    val assembler = entry(
      "sperr-assembler", SperrFp32StreamFramingContracts.assembler)
    val encoder = entry(
      "zstd-encoder",
      ZstdCompressedBackendContracts.encoderForRawFormat(rawFormat))
    val decoder = entry(
      "zstd-decoder",
      ZstdCompressedBackendContracts.decoderForRawFormat(rawFormat))
    val parser = entry(
      "sperr-parser", SperrFp32StreamFramingContracts.parser)
    val graph = requireGraph(
      "sperr-zstd-explicit-raw-binding",
      ModuleInstanceGraph.build(
        ModuleIdentity.requireValid(
          "modularhwcomp.experiment.sperr-zstd-explicit-raw-binding"),
        Vector(assembler, encoder, decoder, parser),
        Vector(
          ModuleInstanceEdge(
            assembler.identity, "out", encoder.identity, "in"),
          ModuleInstanceEdge(
            encoder.identity, "out", decoder.identity, "in"),
          ModuleInstanceEdge(
            decoder.identity, "out", parser.identity, "in"))))
    reportControl("sperr-zstd-explicit-raw-binding", graph)
  }

  it should "record optionality as outside direct compatibility checking" in {
    val optionalSink = collectorIn.copy(
      semantics = collectorIn.semantics.copy(optional = true))
    val result = TypeCompatibility.ports(schedulerOut, optionalSink)
    assert(result == TypeCompatibility.Direct)
    println(
      "CONTRACT_VALUE_LIMIT" +
        "|dimension=optionality" +
        "|outcome=not-checked" +
        "|scope=direct compatibility ignores optionality; runtime cardinality, " +
        "liveness, and undeclared physical wires require separate evidence")
  }
}
