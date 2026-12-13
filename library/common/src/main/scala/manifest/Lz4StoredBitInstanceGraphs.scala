/*
 * ReMoZ | manifest | Lz4StoredBitInstanceGraphs
 *
 * Declared physical connections inside the unbuffered LZ4 stored-bit top.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Declared physical connections inside the unbuffered LZ4 stored-bit top.
  *
  * The complete compressor and decompressor intentionally remain hierarchical
  * native nodes. The controller is explicit because it arbitrates two child
  * commands and joins child results, transport errors, and sink completion;
  * representing those relationships as direct fan-out/fan-in edges would lie
  * about ready/valid behavior.
  */
object Lz4StoredBitInstanceGraphs {
  /** The graph is implementation evidence for the public composite contract. */
  val graphIdentity: ModuleIdentity = Lz4StoredBitContracts.roundTripIdentity

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /**
    * Builds the exact seven-node, eighteen-edge graph selected by
    * [[modularhwcomp.pipelines.lz4.Lz4StoredBitRoundTrip]] when its optional
    * codec bridge buffer is disabled.
    */
  def roundTrip(
      sourceFormat: ScalarFormat,
      maxFrameBytes: Int = 64,
      tokenLiteralBytes: Int = 8,
      tableEntries: Int = 16,
      codecBytes: Int = 4,
      useProductionStorage: Boolean = false,
      insertCodecBridgeBuffer: Boolean = false
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    require(!insertCodecBridgeBuffer,
      "the seven-node declared-edge graph models only the unbuffered LZ4 composite")

    val control = entry(
      "control",
      Lz4StoredBitContracts.controller(sourceFormat, maxFrameBytes)
    )
    val ingressGuard = entry(
      "ingress.guard",
      Lz4StoredBitContracts.sampleGuard(sourceFormat, lanes = 1)
    )
    val serializer = entry(
      "serializer",
      ScalarFormatTransportContracts.serializer(sourceFormat)
    )
    val compressor = entry(
      "compressor",
      Lz4StoredBitContracts.compressor(
        maxFrameBytes = maxFrameBytes,
        tokenLiteralBytes = tokenLiteralBytes,
        tableEntries = tableEntries,
        outBytes = codecBytes,
        useBlockRamCandidateTable = useProductionStorage,
        useBlockRamCandidateMetadata = useProductionStorage,
        useRegisteredCompareBoundary = useProductionStorage,
        useBlockRamSourceStorage = useProductionStorage,
        useBlockRamContainerStorage = useProductionStorage,
        useDirectTokenBlockSerializer = true,
        useBlockRamFormatStorage = useProductionStorage,
        useRegisteredCandidateHashAddress = true,
        useCandidateResponseCaptureOverlap = true,
        sourceFormat = Some(sourceFormat)
      )
    )
    val decompressor = entry(
      "decompressor",
      Lz4StoredBitContracts.decompressor(
        maxFrameBytes = maxFrameBytes,
        tokenLiteralBytes = tokenLiteralBytes,
        inBytes = codecBytes,
        useBlockRamHistory = useProductionStorage,
        registerParserInput = true,
        stageSequenceValidation = false,
        useDirectTokenParser = true,
        useBlockRamContainerStorage = useProductionStorage,
        useBlockRamFormatStorage = useProductionStorage,
        sourceFormat = Some(sourceFormat)
      )
    )
    val parser = entry(
      "parser",
      ScalarFormatTransportContracts.parser(sourceFormat)
    )
    val egressGuard = entry(
      "egress.guard",
      Lz4StoredBitContracts.sampleGuard(sourceFormat, lanes = 1)
    )

    val entries = Vector(
      control,
      ingressGuard,
      serializer,
      compressor,
      decompressor,
      parser,
      egressGuard
    )
    val edges = Vector(
      ModuleInstanceEdge(ingressGuard.identity, "out", serializer.identity, "in"),
      ModuleInstanceEdge(serializer.identity, "out", compressor.identity, "in"),
      ModuleInstanceEdge(compressor.identity, "out", decompressor.identity, "in"),
      ModuleInstanceEdge(decompressor.identity, "out", parser.identity, "in"),
      ModuleInstanceEdge(parser.identity, "out", egressGuard.identity, "in"),
      ModuleInstanceEdge(control.identity, "ingress_cfg", ingressGuard.identity, "cfg"),
      ModuleInstanceEdge(control.identity, "egress_cfg", egressGuard.identity, "cfg"),
      ModuleInstanceEdge(control.identity, "compressor_cfg", compressor.identity, "cfg"),
      ModuleInstanceEdge(control.identity, "decompressor_cfg", decompressor.identity, "cfg"),
      ModuleInstanceEdge(compressor.identity, "result", control.identity,
        "compressor_result"),
      ModuleInstanceEdge(decompressor.identity, "result", control.identity,
        "decompressor_result"),
      ModuleInstanceEdge(ingressGuard.identity, "error", control.identity, "ingress_error"),
      ModuleInstanceEdge(serializer.identity, "error", control.identity, "source_error"),
      ModuleInstanceEdge(parser.identity, "error", control.identity, "parser_error"),
      ModuleInstanceEdge(egressGuard.identity, "error", control.identity, "sink_error"),
      ModuleInstanceEdge(egressGuard.identity, "done", control.identity, "sink_done"),
      ModuleInstanceEdge(control.identity, "ingress_clear", ingressGuard.identity, "clear"),
      ModuleInstanceEdge(control.identity, "egress_clear", egressGuard.identity, "clear")
    )

    ModuleInstanceGraph.build(graphIdentity, entries, edges)
  }
}
