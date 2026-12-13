/*
 * ReMoZ | manifest | CompactHuffmanTreeByteContracts
 *
 * Strict native contracts for the reusable compact preorder tree format.
 * - Methods: byteFrame, parseConfig, frameInfo.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Strict native contracts for the reusable compact preorder tree format.
  *
  * The format is intentionally independent of BOH1, PEH1, and HPEZ. Every
  * node contributes one tag byte (zero internal, one leaf); a leaf then
  * contributes one little-endian 8-, 16-, or 32-bit symbol. Capacity and
  * symbol-width bindings are part of the payload type, so equal ByteBeat
  * wires with different grammars are not directly connectable.
  */
object CompactHuffmanTreeByteContracts {
  val serializerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.format.compact-huffman-preorder-byte-serializer")
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.format.compact-huffman-preorder-byte-parser")

  val parseConfigSchema =
    "modularhwcomp.record.compact-huffman-preorder-parse-config"
  val frameInfoSchema =
    "modularhwcomp.record.compact-huffman-preorder-frame-info"

  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val configuration = PortSemantics(
    PortRole.Configuration, TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration, OrderingSemantics.InOrder)
  private val metadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val pulse = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val status = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private def countBits(maxInclusive: Int): Int = {
    require(maxInclusive >= 1)
    Integer.SIZE - Integer.numberOfLeadingZeros(maxInclusive)
  }

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    })

  private def requireParameters(
      symbolBits: Int,
      sampleBits: Int,
      maxCodeEntries: Int
  ): Unit = {
    require(Seq(8, 16, 32).contains(sampleBits))
    require(symbolBits >= 1 && symbolBits <= sampleBits)
    require(maxCodeEntries >= 2 && maxCodeEntries <= 256)
  }

  def byteFrame(
      symbolBits: Int,
      sampleBits: Int,
      maxCodeEntries: Int
  ): PayloadType.Bytes = {
    requireParameters(symbolBits, sampleBits, maxCodeEntries)
    val identity = ModuleIdentity.requireValid(
      s"modularhwcomp.format.compact-huffman-preorder-v1-" +
        s"s$symbolBits-p$sampleBits-e$maxCodeEntries")
    PayloadType.Bytes(1, Some(identity.value))
  }

  def parseConfig(
      symbolBits: Int,
      sampleBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    requireParameters(symbolBits, sampleBits, maxCodeEntries)
    require(maxFrameSymbols >= 1 && maxFrameSymbols <= 4096)
    require(maxCodeBits >= 1 && maxCodeBits <= 127)
    require(frameIdBits >= 1)
    val maxNodes = 2 * maxCodeEntries - 1
    val maxBytes = maxNodes + maxCodeEntries * (sampleBits / 8)
    record(
      parseConfigSchema,
      "frame-id-bits" -> frameIdBits.toString,
      "leaf-count-bits" -> countBits(maxCodeEntries).toString,
      "max-bytes" -> maxBytes.toString,
      "max-code-bits" -> maxCodeBits.toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "sample-bits" -> sampleBits.toString,
      "symbol-bits" -> symbolBits.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString,
      "tree-byte-count-bits" -> countBits(maxBytes).toString)
  }

  def frameInfo(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    require(symbolBits >= 1)
    require(maxFrameSymbols >= 1 && maxFrameSymbols <= 4096)
    require(maxCodeEntries >= 2 && maxCodeEntries <= 256)
    require(frameIdBits >= 1)
    val maxNodes = 2 * maxCodeEntries - 1
    record(
      frameInfoSchema,
      "frame-id-bits" -> frameIdBits.toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "max-nodes" -> maxNodes.toString,
      "node-count-bits" -> countBits(maxNodes).toString,
      "symbol-bits" -> symbolBits.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString)
  }

  def serializer(
      symbolBits: Int,
      sampleBits: Int,
      maxCodeEntries: Int
  ): ModuleContract = {
    requireParameters(symbolBits, sampleBits, maxCodeEntries)
    ModuleContract(
      identity = serializerIdentity,
      displayName = "Compact preorder Huffman-tree byte serializer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          SparseHuffmanAddressedTreeTraversalContracts.preorderBeat(
            symbolBits, maxCodeEntries),
          frameData,
          "one connected full-binary root-left-right node stream; visit indices, " +
            "markers, node shape, and canonical internal symbols are rechecked"),
        PortContract(
          "out", PortDirection.Output,
          byteFrame(symbolBits, sampleBits, maxCodeEntries),
          frameData,
          "one tag byte per node plus little-endian leaf symbols; output is held " +
            "stable under stall and frame markers cover the complete byte record"),
        PortContract(
          "error", PortDirection.Output, errorPayload, pulse,
          "one ProtocolViolation pulse; a late malformed node can follow an " +
            "already accepted byte prefix, which the parent must discard"),
        PortContract(
          "busy", PortDirection.Output, busyPayload, status,
          "high while a partial tree frame or retained node is present")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1 + sampleBits / 8),
      inverse = Some(parserIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-code-entries" -> maxCodeEntries.toString,
        "sample-bits" -> sampleBits.toString,
        "symbol-bits" -> symbolBits.toString))
  }

  def parser(
      symbolBits: Int,
      sampleBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireParameters(symbolBits, sampleBits, maxCodeEntries)
    require(maxFrameSymbols >= 1 && maxFrameSymbols <= 4096)
    require(maxCodeBits >= 1 && maxCodeBits <= 127)
    require(frameIdBits >= 1)
    val maxNodes = 2 * maxCodeEntries - 1
    ModuleContract(
      identity = parserIdentity,
      displayName = "Validating compact preorder Huffman-tree byte parser",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          parseConfig(
            symbolBits, sampleBits, maxFrameSymbols, maxCodeEntries,
            maxCodeBits, frameIdBits),
          configuration,
          "authoritative frame identity, symbol/leaf counts, and exact tree-byte " +
            "count supplied by the enclosing format"),
        PortContract(
          "in", PortDirection.Input,
          byteFrame(symbolBits, sampleBits, maxCodeEntries),
          frameData,
          "one compact tree record with exact byte count and canonical markers"),
        PortContract(
          "info", PortDirection.Output,
          frameInfo(
            symbolBits, maxFrameSymbols, maxCodeEntries, frameIdBits),
          metadata,
          "validated identity and symbol/node counts published before node replay"),
        PortContract(
          "node", PortDirection.Output,
          MsbHuffmanContracts.treeNodeFrame(symbolBits, maxNodes),
          configuration,
          "validated ordered forward-child full-binary nodes directly compatible " +
            "with the generic streamed-tree Huffman decoder"),
        PortContract(
          "error", PortDirection.Output, errorPayload, pulse,
          "one MalformedStream pulse for tag, marker, byte-count, depth, leaf-count, " +
            "duplicate-symbol, padding, or topology faults; no nodes are published")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = None,
      inverse = Some(serializerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-code-bits" -> maxCodeBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "sample-bits" -> sampleBits.toString,
        "symbol-bits" -> symbolBits.toString))
  }
}
