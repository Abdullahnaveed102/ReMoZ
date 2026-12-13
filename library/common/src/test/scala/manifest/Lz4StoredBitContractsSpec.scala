/*
 * ReMoZ | manifest | Lz4StoredBitContractsSpec
 *
 * - Describe the exact seven-node and eighteen-edge unbuffered RTL graph.
 * - Bind every public composite constructor choice except moduleId.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{PayloadType, PortRole, RecordParameterBinding}
import org.scalatest.flatspec.AnyFlatSpec

class Lz4StoredBitContractsSpec extends AnyFlatSpec {
  behavior of "native LZ4 stored-bit contracts"

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
    identity
  )

  private def bindingMap(entry: ModuleInstanceEntry): Map[String, String] =
    entry.contract.elaborationParameters.map(binding => binding.name -> binding.value).toMap

  it should "describe the exact seven-node and eighteen-edge unbuffered RTL graph" in {
    val graph = requireGraph(Lz4StoredBitInstanceGraphs.roundTrip(
      sourceFormat = ScalarFormat.binary16,
      maxFrameBytes = 4096,
      tokenLiteralBytes = 8,
      tableEntries = 4096,
      codecBytes = 4,
      useProductionStorage = true
    ))

    assert(graph.nodeCount == 7)
    assert(graph.edgeCount == 18)
    assert(graph.nativeNodeCount == 7)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet == Set(
      "control", "ingress.guard", "serializer", "compressor", "decompressor",
      "parser", "egress.guard"
    ))

    val declared = graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}").toSet
    assert(declared == Set(
      "serializer.out->compressor.in",
      "ingress.guard.out->serializer.in",
      "compressor.out->decompressor.in",
      "decompressor.out->parser.in",
      "parser.out->egress.guard.in",
      "control.ingress_cfg->ingress.guard.cfg",
      "control.egress_cfg->egress.guard.cfg",
      "control.compressor_cfg->compressor.cfg",
      "control.decompressor_cfg->decompressor.cfg",
      "compressor.result->control.compressor_result",
      "decompressor.result->control.decompressor_result",
      "serializer.error->control.source_error",
      "ingress.guard.error->control.ingress_error",
      "parser.error->control.parser_error",
      "egress.guard.error->control.sink_error",
      "egress.guard.done->control.sink_done",
      "control.ingress_clear->ingress.guard.clear",
      "control.egress_clear->egress.guard.clear"
    ))

    val compressor = graph.registry.identities.find(_.instanceKey == "compressor")
      .flatMap(graph.registry.entry).getOrElse(fail("missing compressor node"))
    val decompressor = graph.registry.identities.find(_.instanceKey == "decompressor")
      .flatMap(graph.registry.entry).getOrElse(fail("missing decompressor node"))
    assert(bindingMap(compressor)("source-format") == "ieee-binary16")
    assert(bindingMap(compressor)("use-block-ram-candidate-table") == "true")
    assert(bindingMap(compressor)("use-direct-token-block-serializer") == "true")
    assert(bindingMap(decompressor)("source-format") == "ieee-binary16")
    assert(bindingMap(decompressor)("use-block-ram-history") == "true")
    assert(bindingMap(decompressor)("use-direct-token-parser") == "true")
  }

  it should "bind every public composite constructor choice except moduleId" in {
    val contract = Lz4StoredBitContracts.roundTrip(
      sourceFormat = ScalarFormat.binary32,
      maxFrameBytes = 4096,
      tokenLiteralBytes = 16,
      tableEntries = 2048,
      codecBytes = 8,
      useProductionStorage = true,
      insertCodecBridgeBuffer = true
    )

    assert(contract.elaborationParameters.map(_.name).toSet == Set(
      "codec-bytes",
      "insert-codec-bridge-buffer",
      "max-frame-bytes",
      "source-format",
      "table-entries",
      "token-literal-bytes",
      "use-production-storage"
    ))
    assert(!contract.elaborationParameters.exists(_.name == "module-id"))
    assert(contract.inputs.map(_.name).toSet == Set("cfg", "in"))
    assert(contract.outputs.map(_.name).toSet == Set("out", "result"))
    assert(contract.inputs.find(_.name == "in").exists(_.payload ==
      PayloadType.Scalar(ScalarFormat.binary32)))
    assert(contract.outputs.find(_.name == "out").exists(_.payload ==
      PayloadType.Scalar(ScalarFormat.binary32)))
    assert(Lz4StoredBitInstanceGraphs.graphIdentity == contract.identity)
  }

  it should "bind every compressor and inverse constructor choice except moduleId" in {
    val compressorNames = Lz4StoredBitContracts.compressor(
      sourceFormat = Some(ScalarFormat.binary16)
    ).elaborationParameters.map(_.name).toSet
    assert(compressorNames == Set(
      "max-frame-bytes",
      "out-bytes",
      "source-format",
      "table-entries",
      "token-literal-bytes",
      "use-block-ram-candidate-metadata",
      "use-block-ram-candidate-table",
      "use-block-ram-container-storage",
      "use-block-ram-format-storage",
      "use-block-ram-source-storage",
      "use-candidate-response-capture-overlap",
      "use-direct-token-block-serializer",
      "use-registered-candidate-hash-address",
      "use-registered-compare-boundary"
    ))

    val decompressorNames = Lz4StoredBitContracts.decompressor(
      sourceFormat = Some(ScalarFormat.binary16)
    ).elaborationParameters.map(_.name).toSet
    assert(decompressorNames == Set(
      "in-bytes",
      "max-frame-bytes",
      "register-parser-input",
      "source-format",
      "stage-sequence-validation",
      "token-literal-bytes",
      "use-block-ram-container-storage",
      "use-block-ram-format-storage",
      "use-block-ram-history",
      "use-direct-token-parser"
    ))

    assert(!compressorNames.contains("module-id"))
    assert(!decompressorNames.contains("module-id"))
  }

  it should "expose exact controller and sample-guard physical ports" in {
    val controller = Lz4StoredBitContracts.controller(ScalarFormat.binary16, 4096)
    val scalarCfgPayload = PayloadType.Record(
      "modularhwcomp.record.frame-command",
      Vector(
        RecordParameterBinding("count-domain", "scalar"),
        RecordParameterBinding("max-items", "2048"),
        RecordParameterBinding("signed-data", "false"),
        RecordParameterBinding("storage-bits", "16")
      )
    )
    val byteCfgPayload = PayloadType.Record(
      "modularhwcomp.record.frame-command",
      Vector(
        RecordParameterBinding("count-domain", "byte"),
        RecordParameterBinding("max-items", "4096"),
        RecordParameterBinding("signed-data", "false"),
        RecordParameterBinding("storage-bits", "16")
      )
    )
    assert(controller.inputs.find(_.name == "cfg").exists(_.payload == scalarCfgPayload))
    assert(controller.outputs.filter(port =>
      Set("compressor_cfg", "decompressor_cfg").contains(port.name)
    ).forall(_.payload == byteCfgPayload))
    assert(controller.outputs.find(_.name == "abort")
      .exists(_.semantics.role == PortRole.Sideband))
    val unboundCfg = Lz4StoredBitContracts.compressor().inputs
      .find(_.name == "cfg").getOrElse(fail("missing unbound compressor cfg"))
    assert(unboundCfg.payload == PayloadType.Record(
      "modularhwcomp.record.frame-command",
      Vector(
        RecordParameterBinding("count-domain", "byte"),
        RecordParameterBinding("max-items", "64"),
        RecordParameterBinding("signed-data", "false"),
        RecordParameterBinding("storage-bits", "runtime")
      )
    ))
    assert(controller.inputs.map(_.name).toSet == Set(
      "cfg", "compressor_result", "decompressor_result", "ingress_error",
      "source_error", "parser_error", "sink_error", "sink_done"
    ))
    assert(controller.outputs.map(_.name).toSet == Set(
      "ingress_cfg", "egress_cfg", "compressor_cfg", "decompressor_cfg",
      "result", "abort", "ingress_clear", "egress_clear", "public_data_enable"
    ))
    assert(controller.inputs.find(_.name == "sink_done").exists(_.payload ==
      PayloadType.Record("modularhwcomp.record.framed-sample-completion")))

    val guard = Lz4StoredBitContracts.sampleGuard(ScalarFormat.binary16, 1)
    assert(guard.inputs.map(_.name).toSet == Set("cfg", "clear", "in"))
    assert(guard.outputs.map(_.name).toSet == Set("out", "done", "error"))
    assert(guard.outputs.find(_.name == "done").exists(_.payload ==
      PayloadType.Record("modularhwcomp.record.framed-sample-completion")))
  }

  it should "reject a binary16 compressor connected to a binary32 inverse" in {
    val compressorContract = Lz4StoredBitContracts.compressor(
      outBytes = 4,
      sourceFormat = Some(ScalarFormat.binary16)
    )
    val decompressorContract = Lz4StoredBitContracts.decompressor(
      inBytes = 4,
      sourceFormat = Some(ScalarFormat.binary32)
    )
    val compressor = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("compressor", compressorContract),
      compressorContract
    )
    val decompressor = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("decompressor", decompressorContract),
      decompressorContract
    )
    val result = ModuleInstanceGraph.build(
      Lz4StoredBitInstanceGraphs.graphIdentity,
      Seq(compressor, decompressor),
      Seq(ModuleInstanceEdge(compressor.identity, "out", decompressor.identity, "in"))
    )

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" && issue.message.contains("encoded format mismatch")
    )))
  }

  it should "keep every published typed stored-bit graph identity distinct" in {
    val formats = Vector(
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.UInt(32),
      ScalarFormat.SInt(32),
      ScalarFormat.binary16,
      ScalarFormat.BFloat16,
      ScalarFormat.binary32,
      ScalarFormat.Opaque(16, "example.detector-word")
    )
    val encodedIdentities = formats.map(format =>
      Lz4StoredBitContracts.encodedFormatIdentity(Some(format)))
    assert(encodedIdentities.distinct.size == formats.size)
    formats.foreach(format =>
      assert(requireGraph(Lz4StoredBitInstanceGraphs.roundTrip(format)).isFullyNative))
  }

  it should "reject the buffered variant rather than omitting its physical node" in {
    val error = intercept[IllegalArgumentException] {
      Lz4StoredBitInstanceGraphs.roundTrip(
        ScalarFormat.binary16,
        insertCodecBridgeBuffer = true
      )
    }
    assert(error.getMessage.contains("seven-node"))
  }

  it should "satisfy category policy for every native contract kind" in {
    val contracts = Vector(
      Lz4StoredBitContracts.compressor(sourceFormat = Some(ScalarFormat.binary16)),
      Lz4StoredBitContracts.decompressor(sourceFormat = Some(ScalarFormat.binary16)),
      Lz4StoredBitContracts.controller(ScalarFormat.binary16),
      Lz4StoredBitContracts.sampleGuard(ScalarFormat.binary16),
      Lz4StoredBitContracts.roundTrip(ScalarFormat.binary16)
    )
    contracts.foreach(contract =>
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        s"${contract.identity}: ${CategoryContractPolicy.validate(contract)}"))
    assert(contracts.forall(_.legacy.isEmpty))
    assert(contracts.forall(_.ports.forall(_.direction != null)))
  }
}
