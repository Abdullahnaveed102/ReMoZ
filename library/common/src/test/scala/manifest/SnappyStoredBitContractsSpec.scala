/*
 * ReMoZ | manifest | SnappyStoredBitContractsSpec
 *
 * - Describe the exact fully-native unbuffered composition.
 * - Bind every physical child constructor choice except moduleId.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{PayloadType, RecordParameterBinding}
import org.scalatest.flatspec.AnyFlatSpec

class SnappyStoredBitContractsSpec extends AnyFlatSpec {
  behavior of "native Snappy stored-bit contracts"

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity
  )

  private def bindings(entry: ModuleInstanceEntry): Map[String, String] =
    entry.contract.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap

  it should "describe the exact fully-native unbuffered composition" in {
    val graph = requireGraph(SnappyStoredBitInstanceGraphs.roundTrip(
      sourceFormat = ScalarFormat.binary32,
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
      "control", "ingress.guard", "serializer", "compressor",
      "decompressor", "parser", "egress.guard"
    ))

    val compressor = graph.registry.identities.find(_.instanceKey == "compressor")
      .flatMap(graph.registry.entry).getOrElse(fail("missing compressor"))
    val inverse = graph.registry.identities.find(_.instanceKey == "decompressor")
      .flatMap(graph.registry.entry).getOrElse(fail("missing decompressor"))
    assert(bindings(compressor)("source-format") == "ieee-binary32")
    assert(bindings(compressor)("use-block-ram-candidate-table") == "true")
    assert(bindings(compressor)("use-block-ram-container-storage") == "true")
    assert(bindings(inverse)("source-format") == "ieee-binary32")
    assert(bindings(inverse)("use-block-ram-history") == "true")
    assert(bindings(inverse)("use-block-ram-format-storage") == "true")
    assert(bindings(inverse)("use-direct-token-parser") == "true")
  }

  it should "bind every physical child constructor choice except moduleId" in {
    val compressorNames = SnappyStoredBitContracts.compressor(
      sourceFormat = Some(ScalarFormat.binary16)
    ).elaborationParameters.map(_.name).toSet
    assert(compressorNames == Set(
      "max-frame-bytes", "out-bytes", "source-format", "table-entries",
      "token-literal-bytes", "use-block-ram-candidate-metadata",
      "use-block-ram-candidate-table", "use-block-ram-container-storage",
      "use-block-ram-source-storage", "use-candidate-response-capture-overlap",
      "use-registered-candidate-hash-address",
      "use-registered-compare-boundary"
    ))

    val inverseNames = SnappyStoredBitContracts.decompressor(
      sourceFormat = Some(ScalarFormat.binary16)
    ).elaborationParameters.map(_.name).toSet
    assert(inverseNames == Set(
      "in-bytes", "max-frame-bytes", "register-parser-input",
      "source-format", "token-literal-bytes",
      "use-block-ram-container-storage", "use-block-ram-format-storage",
      "use-block-ram-history", "use-direct-token-parser"
    ))
    assert(!compressorNames.contains("module-id"))
    assert(!inverseNames.contains("module-id"))
  }

  it should "bind public lifecycle accounting and scalar-domain shape" in {
    val controller =
      SnappyStoredBitContracts.controller(ScalarFormat.binary16, 4096)
    assert(controller.reuseScope == ReuseScope.GenericPrimitive)
    val controllerBindings = controller.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap
    assert(controllerBindings == Map(
      "expected-inverse-block-count" -> "compressor-record-count",
      "inverse-block-count-policy" -> "match-compressor",
      "minimum-encoded-bytes" -> "25",
      "max-frame-bytes" -> "4096",
      "source-format" -> "ieee-binary16"
    ))
    val scalarCfg = PayloadType.Record(
      "modularhwcomp.record.frame-command",
      Vector(
        RecordParameterBinding("count-domain", "scalar"),
        RecordParameterBinding("max-items", "2048"),
        RecordParameterBinding("signed-data", "false"),
        RecordParameterBinding("storage-bits", "16")
      )
    )
    assert(controller.inputs.find(_.name == "cfg").exists(_.payload == scalarCfg))

    val composite = SnappyStoredBitContracts.roundTrip(
      ScalarFormat.binary16, maxFrameBytes = 4096, tableEntries = 4096)
    assert(composite.inputs.find(_.name == "in")
      .exists(_.payload == PayloadType.Scalar(ScalarFormat.binary16)))
    assert(composite.outputs.find(_.name == "out")
      .exists(_.payload == PayloadType.Scalar(ScalarFormat.binary16)))
    assert(composite.elaborationParameters.map(_.name).toSet == Set(
      "codec-bytes", "insert-codec-bridge-buffer", "max-frame-bytes",
      "source-format", "table-entries", "token-literal-bytes",
      "use-production-storage"
    ))
  }

  it should "reject equal-width semantic relabeling inside the encoded graph" in {
    val compressorContract = SnappyStoredBitContracts.compressor(
      sourceFormat = Some(ScalarFormat.binary16))
    val inverseContract = SnappyStoredBitContracts.decompressor(
      sourceFormat = Some(ScalarFormat.BFloat16))
    val compressor = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("compressor", compressorContract),
      compressorContract)
    val inverse = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("inverse", inverseContract),
      inverseContract)
    val result = ModuleInstanceGraph.build(
      SnappyStoredBitInstanceGraphs.graphIdentity,
      Seq(compressor, inverse),
      Seq(ModuleInstanceEdge(
        compressor.identity, "out", inverse.identity, "in")))

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" &&
        issue.message.contains("encoded format mismatch"))))
  }

  it should "keep selected scalar representations distinct" in {
    val formats = Vector(
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.binary16,
      ScalarFormat.BFloat16,
      ScalarFormat.binary32,
      ScalarFormat.Opaque(16, "example.detector-word")
    )
    val identities = formats.map(format =>
      SnappyStoredBitContracts.encodedFormatIdentity(Some(format)))
    assert(identities.distinct.size == formats.size)
    formats.foreach(format =>
      assert(requireGraph(
        SnappyStoredBitInstanceGraphs.roundTrip(format)).isFullyNative))
  }

  it should "satisfy category policy without legacy ports" in {
    val contracts = Vector(
      SnappyStoredBitContracts.compressor(
        sourceFormat = Some(ScalarFormat.binary32)),
      SnappyStoredBitContracts.decompressor(
        sourceFormat = Some(ScalarFormat.binary32)),
      SnappyStoredBitContracts.controller(ScalarFormat.binary32),
      SnappyStoredBitContracts.sampleGuard(ScalarFormat.binary32),
      SnappyStoredBitContracts.roundTrip(ScalarFormat.binary32)
    )
    contracts.foreach { contract =>
      val issues = CategoryContractPolicy.validate(contract)
      assert(issues.isEmpty, s"${contract.identity}: $issues")
      assert(contract.legacy.isEmpty)
    }
  }

  it should "reject a graph that omits the optional buffer node" in {
    val error = intercept[IllegalArgumentException] {
      SnappyStoredBitInstanceGraphs.roundTrip(
        ScalarFormat.binary16, insertCodecBridgeBuffer = true)
    }
    assert(error.getMessage.contains("seven-node"))
  }
}
