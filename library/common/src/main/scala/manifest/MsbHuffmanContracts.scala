/*
 * ReMoZ | manifest | MsbHuffmanContracts
 *
 * Native contracts for reusable MSB-first prefix/Huffman coding boundaries.
 * - Methods: encodedBitCapacity, byteCapacity, treeNodeCapacity.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Native contracts for reusable MSB-first prefix/Huffman coding boundaries.
  *
  * Every bounded physical record carries its capacities and grammar in the
  * payload type. Equal wire widths therefore do not make differently bounded
  * symbol, bit, byte, codebook, or tree streams directly compatible.
  */
object MsbHuffmanContracts {
  val prefixEncoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.huffman-prefix-encoder"
  )
  val addressedPrefixEncoderIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.generic.coding.huffman-prefix-encoder-addressed"
    )
  val sparseLookupPrefixEncoderIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.generic.coding.huffman-prefix-encoder-sparse-lookup"
    )
  val sparseLookupPrefixDecoderIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.generic.coding.huffman-prefix-decoder-sparse-lookup"
    )
  val prefixDecoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.huffman-prefix-decoder"
  )
  val bitToByteIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.msb-entropy-bit-to-byte"
  )
  val framedBitToByteIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.framed-msb-entropy-bit-to-byte"
  )
  val byteToBitIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.msb-byte-to-entropy-bit"
  )
  val treeByteDecoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.huffman-tree-msb-byte-decoder"
  )

  val entropySymbolFrameSchema =
    "modularhwcomp.record.entropy-symbol-frame"
  val entropyBitFrameSchema =
    "modularhwcomp.record.msb-entropy-bit-frame"
  val entropyByteFrameSchema =
    "modularhwcomp.record.msb-entropy-byte-frame"
  val huffmanCodebookSchema =
    "modularhwcomp.record.huffman-codebook"
  val huffmanCodebookLoadConfigSchema =
    "modularhwcomp.record.huffman-codebook-load-config"
  val huffmanCodebookEntryBeatSchema =
    "modularhwcomp.record.huffman-codebook-entry-beat"

  val uncheckedPrefixCandidate = "unchecked-prefix-candidate"
  val validatedPrefixFree = "validated-prefix-free"
  val entropyByteConfigSchema =
    "modularhwcomp.record.entropy-byte-config"
  val entropyBitPackConfigSchema =
    "modularhwcomp.record.entropy-bit-pack-config"
  val entropyByteFrameInfoSchema =
    "modularhwcomp.record.entropy-byte-frame-info"
  val treeDecodeConfigSchema =
    "modularhwcomp.record.huffman-tree-decode-config"
  val treeNodeFrameSchema =
    "modularhwcomp.record.huffman-tree-node-frame"

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val streamedFrameConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    }
  )

  private def countBits(maxInclusive: Int): Int = {
    require(maxInclusive >= 1, "counter capacity must be positive")
    Integer.SIZE - Integer.numberOfLeadingZeros(maxInclusive)
  }

  private def indexBits(capacity: Int): Int = {
    require(capacity >= 1, "index capacity must be positive")
    math.max(
      1,
      Integer.SIZE - Integer.numberOfLeadingZeros(capacity - 1)
    )
  }

  private def requireCounterCapacity(value: Int, label: String): Unit =
    require(
      value <= Int.MaxValue - 1,
      s"$label exceeds the RTL's safe +1 counter range"
    )

  private def requireEntropyAdapterCapacity(maxBits: Int): Unit = {
    require(maxBits >= 1, "entropy adapter maxBits must be positive")
    require(
      maxBits <= Int.MaxValue - 7,
      "entropy adapter maxBits exceeds the RTL's safe +7 byte-count range"
    )
  }

  private def requireHuffmanParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int
  ): Unit = {
    require(symbolBits >= 1, "Huffman symbolBits must be positive")
    require(maxFrameSymbols >= 1, "Huffman maxFrameSymbols must be positive")
    require(maxCodeEntries >= 1, "Huffman maxCodeEntries must be positive")
    require(maxCodeBits >= 1, "Huffman maxCodeBits must be positive")
    require(frameIdBits >= 1, "Huffman frameIdBits must be positive")
    requireCounterCapacity(maxFrameSymbols, "Huffman maxFrameSymbols")
    requireCounterCapacity(maxCodeEntries, "Huffman maxCodeEntries")
    requireCounterCapacity(maxCodeBits, "Huffman maxCodeBits")
    encodedBitCapacity(maxFrameSymbols, maxCodeBits)
  }

  private def requireAddressedHuffmanParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int
  ): Unit = {
    requireHuffmanParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )
    require(
      symbolBits <= 8,
      "addressed Huffman symbolBits must not exceed the 256-row table bound"
    )
    require(
      maxCodeEntries <= (1 << symbolBits),
      "addressed Huffman code-entry capacity exceeds the symbol alphabet"
    )
    require(
      BigInt(1) + countBits(maxCodeBits) + maxCodeBits <= Int.MaxValue,
      "addressed Huffman packed table row exceeds the supported Int width"
    )
  }

  private def requireSparseLookupHuffmanParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int
  ): Unit = {
    requireHuffmanParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )
    require(
      maxCodeEntries <= maxFrameSymbols,
      "sparse-lookup code-entry capacity exceeds frame-symbol capacity"
    )
    require(
      (BigInt(maxCodeEntries) - 1).bitLength <= symbolBits,
      "sparse-lookup code-entry capacity exceeds the symbol alphabet"
    )
    require(
      BigInt(symbolBits) + countBits(maxCodeBits) + maxCodeBits <= Int.MaxValue,
      "sparse-lookup packed codebook row exceeds the supported Int width"
    )
  }

  def encodedBitCapacity(
      maxFrameSymbols: Int,
      maxCodeBits: Int
  ): Int = {
    require(maxFrameSymbols >= 1, "maximum frame symbols must be positive")
    require(maxCodeBits >= 1, "maximum code length must be positive")
    requireCounterCapacity(maxFrameSymbols, "maximum frame symbols")
    requireCounterCapacity(maxCodeBits, "maximum code length")
    val capacity = BigInt(maxFrameSymbols) * BigInt(maxCodeBits)
    require(
      capacity <= Int.MaxValue,
      "maximum encoded bit capacity exceeds the supported Int range"
    )
    capacity.toInt
  }

  def byteCapacity(maxBits: Int): Int = {
    require(maxBits >= 1, "maximum entropy bit count must be positive")
    ((BigInt(maxBits) + 7) / 8).toInt
  }

  def treeNodeCapacity(maxCodeEntries: Int): Int = {
    require(maxCodeEntries >= 1, "maximum code entries must be positive")
    val capacity = BigInt(maxCodeEntries) * 2 - 1
    require(
      capacity <= Int.MaxValue,
      "maximum Huffman tree-node capacity exceeds the supported Int range"
    )
    capacity.toInt
  }

  def entropySymbolFrame(
      symbolBits: Int,
      maxFrameSymbols: Int
  ): PayloadType.Record = {
    require(symbolBits >= 1, "entropy symbol width must be positive")
    require(maxFrameSymbols >= 1, "entropy symbol capacity must be positive")
    record(
      entropySymbolFrameSchema,
      "framing" -> "start-end-markers",
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "symbol-bits" -> symbolBits.toString,
      "symbols-per-beat" -> "1"
    )
  }

  def entropyBitFrame(maxBits: Int): PayloadType.Record = {
    require(maxBits >= 1, "entropy bit capacity must be positive")
    record(
      entropyBitFrameSchema,
      "bit-order" -> "msb-first",
      "bits-per-beat" -> "1",
      "framing" -> "start-end-markers",
      "max-bits" -> maxBits.toString
    )
  }

  def entropyByteFrame(maxBytes: Int): PayloadType.Record = {
    require(maxBytes >= 1, "entropy byte capacity must be positive")
    record(
      entropyByteFrameSchema,
      "bit-order" -> "msb-first",
      "byte-bits" -> "8",
      "bytes-per-beat" -> "1",
      "framing" -> "start-end-markers",
      "max-bytes" -> maxBytes.toString,
      "padding" -> "zero-low-bits"
    )
  }

  def huffmanCodebook(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    requireHuffmanParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )
    record(
      huffmanCodebookSchema,
      "active-entry-layout" -> "active-prefix-inactive-zero",
      "code-alignment" -> "right-aligned",
      "code-length-bits" -> countBits(maxCodeBits).toString,
      "code-order" -> "msb-first",
      "codebook-language" -> "unique-symbol-prefix-free",
      "entry-count-bits" -> countBits(maxCodeEntries).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "max-code-bits" -> maxCodeBits.toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "symbol-bits" -> symbolBits.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString
    )
  }

  def huffmanCodebookLoadConfig(
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    require(maxFrameSymbols >= 1, "addressed Huffman frame capacity must be positive")
    require(maxCodeEntries >= 1, "addressed Huffman entry capacity must be positive")
    require(frameIdBits >= 1, "addressed Huffman frameIdBits must be positive")
    requireCounterCapacity(maxFrameSymbols, "addressed Huffman maxFrameSymbols")
    requireCounterCapacity(maxCodeEntries, "addressed Huffman maxCodeEntries")
    record(
      huffmanCodebookLoadConfigSchema,
      "entry-count-bits" -> countBits(maxCodeEntries).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString
    )
  }

  def huffmanCodebookEntryBeat(
      symbolBits: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      validation: String
  ): PayloadType.Record = {
    require(symbolBits >= 1,
      "Huffman symbolBits must be positive")
    require(maxCodeEntries >= 1,
      "Huffman entry capacity must be positive")
    require((BigInt(maxCodeEntries) - 1).bitLength <= symbolBits,
      "Huffman entry capacity exceeds the symbol alphabet")
    require(maxCodeBits >= 1,
      "Huffman code width must be positive")
    requireCounterCapacity(maxCodeEntries, "Huffman maxCodeEntries")
    requireCounterCapacity(maxCodeBits, "Huffman maxCodeBits")
    require(
      BigInt(symbolBits) + countBits(maxCodeBits) + maxCodeBits <= Int.MaxValue,
      "Huffman packed codebook row exceeds the supported Int width"
    )
    require(
      Set(uncheckedPrefixCandidate, validatedPrefixFree).contains(validation),
      s"unsupported addressed Huffman validation provenance '$validation'"
    )
    record(
      huffmanCodebookEntryBeatSchema,
      "code-alignment" -> "right-aligned",
      "code-bits" -> maxCodeBits.toString,
      "code-length-bits" -> countBits(maxCodeBits).toString,
      "code-order" -> "msb-first",
      "entries-per-beat" -> "1",
      "entry-index-bits" -> indexBits(maxCodeEntries).toString,
      "framing" -> "start-end-markers",
      "max-code-bits" -> maxCodeBits.toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "symbol-bits" -> symbolBits.toString,
      "validation" -> validation
    )
  }

  def entropyByteConfig(
      maxBits: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    requireEntropyAdapterCapacity(maxBits)
    require(frameIdBits >= 1, "entropy byte frameIdBits must be positive")
    record(
      entropyByteConfigSchema,
      "bit-count-bits" -> countBits(maxBits).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "max-bits" -> maxBits.toString
    )
  }

  def entropyBitPackConfig(
      frameIdBits: Int
  ): PayloadType.Record = {
    require(frameIdBits >= 1, "entropy bit-pack frameIdBits must be positive")
    record(
      entropyBitPackConfigSchema,
      "frame-id-bits" -> frameIdBits.toString
    )
  }

  def entropyByteFrameInfo(
      maxBits: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    requireEntropyAdapterCapacity(maxBits)
    require(frameIdBits >= 1, "entropy byte frame-info frameIdBits must be positive")
    val maxBytes = byteCapacity(maxBits)
    record(
      entropyByteFrameInfoSchema,
      "bit-count-bits" -> countBits(maxBits).toString,
      "byte-count-bits" -> countBits(maxBytes).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "max-bits" -> maxBits.toString,
      "max-bytes" -> maxBytes.toString
    )
  }

  def treeDecodeConfig(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxNodes: Int,
      maxBytes: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    require(symbolBits >= 1, "tree decoder symbolBits must be positive")
    require(maxFrameSymbols >= 1, "tree decoder frame capacity must be positive")
    require(maxNodes >= 1, "tree decoder node capacity must be positive")
    require(maxBytes >= 1, "tree decoder byte capacity must be positive")
    require(frameIdBits >= 1, "tree decoder frameIdBits must be positive")
    requireCounterCapacity(maxFrameSymbols, "tree decoder frame capacity")
    requireCounterCapacity(maxNodes, "tree decoder node capacity")
    requireCounterCapacity(maxBytes, "tree decoder byte capacity")
    require(
      BigInt(maxBytes) * 8 <= Int.MaxValue - 1,
      "tree decoder bit capacity exceeds the RTL's safe +1 counter range"
    )
    require(
      BigInt(1) + symbolBits + 2 * indexBits(maxNodes) <= Int.MaxValue,
      "tree decoder packed-node width exceeds the supported Int range"
    )
    record(
      treeDecodeConfigSchema,
      "bit-count-bits" -> countBits(maxBytes * 8).toString,
      "bit-count-policy" -> "zero-allows-byte-count-only",
      "byte-count-bits" -> countBits(maxBytes).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "max-bytes" -> maxBytes.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "max-nodes" -> maxNodes.toString,
      "node-count-bits" -> countBits(maxNodes).toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString
    )
  }

  def treeNodeFrame(
      symbolBits: Int,
      maxNodes: Int
  ): PayloadType.Record = {
    require(symbolBits >= 1, "tree-node symbolBits must be positive")
    require(maxNodes >= 1, "tree-node capacity must be positive")
    requireCounterCapacity(maxNodes, "tree-node capacity")
    record(
      treeNodeFrameSchema,
      "child-order" -> "forward-indices",
      "max-nodes" -> maxNodes.toString,
      "node-index-bits" -> indexBits(maxNodes).toString,
      "node-order" -> "ordered-indices",
      "symbol-bits" -> symbolBits.toString,
      "tree-validity" -> "prevalidated-full-binary"
    )
  }

  private def huffmanParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int,
      extras: (String, String)*
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      (Seq(
        "frame-id-bits" -> frameIdBits.toString,
        "max-code-bits" -> maxCodeBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "symbol-bits" -> symbolBits.toString
      ) ++ extras): _*
    )

  def huffmanPrefixEncoder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = true
  ): ModuleContract = {
    requireHuffmanParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )
    val maxBits = encodedBitCapacity(maxFrameSymbols, maxCodeBits)
    ModuleContract(
      identity = prefixEncoderIdentity,
      displayName = "Explicit-codebook MSB-first Huffman prefix encoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "codebook",
          PortDirection.Input,
          huffmanCodebook(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            maxCodeBits,
            frameIdBits
          ),
          frameConfiguration,
          if (validateCodebook)
            "arbitrary-order explicit prefix-free codebook validated before symbol " +
              "admission; frameId is captured but not compared or propagated"
          else
            "trusted arbitrary-order explicit prefix-free codebook; all legal-book " +
              "checks are external, and frameId is not compared or propagated"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          entropySymbolFrame(symbolBits, maxFrameSymbols),
          frameData,
          "exactly symbolCount framed symbols, each present in the active codebook; " +
            "early silence is not detectable and reset is required to abandon it"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          entropyBitFrame(maxBits),
          frameData,
          "right-aligned codes emitted one bit per transfer, most-significant bit first"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "UnsupportedConfig for a rejected validated codebook or ProtocolViolation " +
            "for symbol/marker errors; emitted bits are not rolled back and a terminal " +
            "symbol error requires a new codebook"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(maxCodeBits),
      inverse = Some(prefixDecoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = huffmanParameters(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits,
        "validate-codebook" -> validateCodebook.toString
      )
    )
  }

  def huffmanPrefixEncoderAddressed(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = true
  ): ModuleContract = {
    requireAddressedHuffmanParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )
    val maxBits = encodedBitCapacity(maxFrameSymbols, maxCodeBits)
    val entryValidation =
      if (validateCodebook) uncheckedPrefixCandidate else validatedPrefixFree
    ModuleContract(
      identity = addressedPrefixEncoderIdentity,
      displayName = "Stream-loaded addressed MSB-first Huffman prefix encoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          huffmanCodebookLoadConfig(
            maxFrameSymbols,
            maxCodeEntries,
            frameIdBits
          ),
          frameConfiguration,
          "one bounded nonzero symbolCount and entryCount command; frameId is " +
            "accepted but ignored, and every legal command first clears all " +
            "2^symbolBits table rows serially; a silent entry source has no timeout"
        ),
        PortContract(
          "entry",
          PortDirection.Input,
          huffmanCodebookEntryBeat(
            symbolBits,
            maxCodeEntries,
            maxCodeBits,
            entryValidation
          ),
          streamedFrameConfiguration,
          if (validateCodebook)
            "ordered unchecked candidate with exact markers; the encoder checks " +
              "index order, bounded right-aligned nonzero codes, duplicate symbols, " +
              "and prefix-freeness by a serial full-table scan before admission"
          else
            "producer-validated unique-symbol prefix-free codebook with exact " +
              "markers; the encoder still checks index order, bounded right-aligned " +
              "nonzero codes, and duplicates, but skips only the prefix-free scan"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          entropySymbolFrame(symbolBits, maxFrameSymbols),
          frameData,
          "exactly the configured number of marked symbols, each present in the " +
            "loaded table; lookups are registered, early silence has no timeout, " +
            "and a missing or misframed symbol aborts the frame"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          entropyBitFrame(maxBits),
          frameData,
          "one stable bit per transfer from each right-aligned code, emitted " +
            "most-significant bit first with frame markers spanning all codes"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "unbackpressured UnsupportedConfig for cfg/codebook faults or " +
            "ProtocolViolation for symbol faults; already emitted bits are not " +
            "rolled back, so a consumer must discard a partial frame; every fault " +
            "returns to cfg admission and a full reload recovers"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(maxCodeBits),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = huffmanParameters(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits,
        "validate-codebook" -> validateCodebook.toString
      )
    )
  }

  def huffmanPrefixEncoderSparseLookup(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = true
  ): ModuleContract = {
    requireSparseLookupHuffmanParameters(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits, frameIdBits)
    val maxBits = encodedBitCapacity(maxFrameSymbols, maxCodeBits)
    val entryValidation =
      if (validateCodebook) uncheckedPrefixCandidate else validatedPrefixFree
    ModuleContract(
      identity = sparseLookupPrefixEncoderIdentity,
      displayName = "Sparse-table wide-symbol MSB-first Huffman prefix encoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          huffmanCodebookLoadConfig(
            maxFrameSymbols, maxCodeEntries, frameIdBits),
          frameConfiguration,
          "one bounded nonzero symbolCount and entryCount command; frameId is " +
            "accepted but ignored, and only active codebook rows are allocated"),
        PortContract(
          "entry", PortDirection.Input,
          huffmanCodebookEntryBeat(
            symbolBits, maxCodeEntries, maxCodeBits, entryValidation),
          streamedFrameConfiguration,
          if (validateCodebook)
            "ordered unchecked candidates with exact markers; every new entry is " +
              "serially checked against prior active rows for duplicate symbols " +
              "and prefix conflicts before BRAM admission"
          else
            "producer-validated unique-symbol prefix-free entries with exact " +
              "markers; ordering, code bounds, and duplicate symbols remain checked"),
        PortContract(
          "in", PortDirection.Input,
          entropySymbolFrame(symbolBits, maxFrameSymbols),
          frameData,
          "exactly the configured number of marked symbols; each lookup scans " +
            "only active BRAM entries and missing symbols abort the frame"),
        PortContract(
          "out", PortDirection.Output,
          entropyBitFrame(maxBits),
          frameData,
          "one stable MSB-first bit per transfer from the matched right-aligned code"),
        PortContract(
          "error", PortDirection.Output, errorPayload, frameError,
          "unbackpressured UnsupportedConfig for cfg/codebook faults or " +
            "ProtocolViolation for symbol faults; emitted bits are not rolled " +
            "back and a full codebook reload recovers")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(maxCodeBits),
      inverse = Some(sparseLookupPrefixDecoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = huffmanParameters(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits, frameIdBits,
        "lookup" -> "sequential-active-entry-scan",
        "storage" -> "active-entry-bram",
        "validate-codebook" -> validateCodebook.toString)
    )
  }

  def huffmanPrefixDecoderSparseLookup(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = true
  ): ModuleContract = {
    requireSparseLookupHuffmanParameters(
      symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits, frameIdBits)
    val maxBits = encodedBitCapacity(maxFrameSymbols, maxCodeBits)
    val entryValidation =
      if (validateCodebook) uncheckedPrefixCandidate else validatedPrefixFree
    ModuleContract(
      identity = sparseLookupPrefixDecoderIdentity,
      displayName = "Sparse-table wide-symbol MSB-first Huffman prefix decoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg", PortDirection.Input,
          huffmanCodebookLoadConfig(
            maxFrameSymbols, maxCodeEntries, frameIdBits),
          frameConfiguration,
          "one bounded nonzero symbolCount and entryCount command; frameId is " +
            "accepted but ignored, and only active codebook rows are allocated"),
        PortContract(
          "entry", PortDirection.Input,
          huffmanCodebookEntryBeat(
            symbolBits, maxCodeEntries, maxCodeBits, entryValidation),
          streamedFrameConfiguration,
          if (validateCodebook)
            "ordered unchecked candidates checked serially for code bounds, " +
              "duplicate symbols, and prefix conflicts before bit admission"
          else
            "producer-validated unique-symbol prefix-free entries; ordering, " +
              "code bounds, and duplicate symbols remain checked"),
        PortContract(
          "in", PortDirection.Input,
          entropyBitFrame(maxBits),
          frameData,
          "one exact MSB-first bit frame; every retained prefix scans the active " +
            "BRAM rows and physical end must coincide with the final symbol"),
        PortContract(
          "out", PortDirection.Output,
          entropySymbolFrame(symbolBits, maxFrameSymbols),
          frameData,
          "decoded symbols reserved under stall with frame markers regenerated " +
            "from the configured symbolCount"),
        PortContract(
          "error", PortDirection.Output, errorPayload, frameError,
          "unbackpressured UnsupportedConfig for cfg/codebook faults or " +
            "MalformedStream for impossible prefixes and marker/count faults; " +
            "emitted symbols are not rolled back and a full reload recovers")
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(sparseLookupPrefixEncoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = huffmanParameters(
        symbolBits, maxFrameSymbols, maxCodeEntries, maxCodeBits, frameIdBits,
        "lookup" -> "sequential-active-entry-scan",
        "storage" -> "active-entry-bram",
        "validate-codebook" -> validateCodebook.toString)
    )
  }

  def huffmanPrefixDecoder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireHuffmanParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )
    val maxBits = encodedBitCapacity(maxFrameSymbols, maxCodeBits)
    ModuleContract(
      identity = prefixDecoderIdentity,
      displayName = "Explicit-codebook MSB-first Huffman prefix decoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "codebook",
          PortDirection.Input,
          huffmanCodebook(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            maxCodeBits,
            frameIdBits
          ),
          frameConfiguration,
          "arbitrary-order explicit prefix-free codebook validated before bit " +
            "admission; frameId is captured but not compared or propagated"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          entropyBitFrame(maxBits),
          frameData,
          "one exact MSB-first bit frame ending on the configured final symbol"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          entropySymbolFrame(symbolBits, maxFrameSymbols),
          frameData,
          "decoded symbols with frame markers regenerated from configured symbolCount"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "UnsupportedConfig for a rejected codebook or MalformedStream for " +
            "impossible prefixes and marker/count violations; emitted symbols are " +
            "not rolled back and recovery requires a new codebook"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(prefixEncoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = huffmanParameters(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits
      )
    )
  }

  /**
    * Self-terminating MSB packer used directly behind a prefix encoder.
    *
    * Unlike msbEntropyBitToByte, configuration carries only frame identity;
    * exact bit and byte counts are inferred from the accepted terminal bit.
    */
  def framedMsbEntropyBitToByte(
      maxBits: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireEntropyAdapterCapacity(maxBits)
    require(
      frameIdBits >= 1,
      "FramedMsbEntropyBitToByte frameIdBits must be positive"
    )
    val maxBytes = byteCapacity(maxBits)
    ModuleContract(
      identity = framedBitToByteIdentity,
      displayName = "Self-terminating MSB-first entropy bit-to-byte adapter",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          entropyBitPackConfig(frameIdBits),
          frameConfiguration,
          "frame identity only; maxBits is an elaboration bound and the logical " +
            "bit count is inferred from the accepted terminal bit"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          entropyBitFrame(maxBits),
          frameData,
          "one nonempty self-terminating MSB-first bit frame; after each nonterminal " +
            "eighth bit, a full-byte reservation inserts one input bubble even when " +
            "the byte sink is ready, for asymptotic acceptance of 8 bits per 9 cycles"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          entropyByteFrame(maxBytes),
          frameData,
          "scalar bytes with the first bit in bit seven and canonical zero low " +
            "padding in a short terminal byte; already accepted complete bytes are " +
            "not rolled back by a later malformed bit"
        ),
        PortContract(
          "info",
          PortDirection.Output,
          entropyByteFrameInfo(maxBits, frameIdBits),
          frameMetadata,
          "independently backpressured frameId plus the inferred exact bitCount and " +
            "ceil(bitCount/8); terminal byte and info become reserved together"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "registered one-cycle ProtocolViolation for start-marker mismatch or " +
            "CapacityExceeded when maxBits lacks frameEnd, with capacity priority; " +
            "pending partial output is discarded and a clean cfg may be accepted " +
            "during the pulse"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(2),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-bits" -> maxBits.toString
      )
    )
  }

  def msbEntropyBitToByte(
      maxBits: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireEntropyAdapterCapacity(maxBits)
    require(frameIdBits >= 1, "MsbEntropyBitToByte frameIdBits must be positive")
    val maxBytes = byteCapacity(maxBits)
    ModuleContract(
      identity = bitToByteIdentity,
      displayName = "MSB-first entropy bit-to-byte adapter",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          entropyByteConfig(maxBits, frameIdBits),
          frameConfiguration,
          "frame identity and authoritative nonzero bitCount in the range 1..maxBits"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          entropyBitFrame(maxBits),
          frameData,
          "one framed MSB-first bit sequence matching the configured bitCount"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          entropyByteFrame(maxBytes),
          frameData,
          "scalar bytes with the first bit in bit seven and zero low-bit final padding"
        ),
        PortContract(
          "info",
          PortDirection.Output,
          entropyByteFrameInfo(maxBits, frameIdBits),
          frameMetadata,
          "independently backpressured exact frameId, bitCount, and ceil(bitCount/8)"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "ProtocolViolation for invalid configuration or marker/count mismatch; " +
            "emitted complete bytes are not rolled back and recovery requires new cfg"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(2),
      inverse = Some(byteToBitIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-bits" -> maxBits.toString
      )
    )
  }

  def msbByteToEntropyBit(
      maxBits: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireEntropyAdapterCapacity(maxBits)
    require(frameIdBits >= 1, "MsbByteToEntropyBit frameIdBits must be positive")
    val maxBytes = byteCapacity(maxBits)
    ModuleContract(
      identity = byteToBitIdentity,
      displayName = "MSB-first byte-to-entropy-bit adapter",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          entropyByteConfig(maxBits, frameIdBits),
          frameConfiguration,
          "authoritative nonzero bitCount in 1..maxBits; frameId is accepted but " +
            "ignored, so the parent retains frame association"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          entropyByteFrame(maxBytes),
          frameData,
          "exact scalar-byte count and markers for bitCount; canonical zero low " +
            "padding is a caller precondition because ignored bits are not validated"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          entropyBitFrame(maxBits),
          frameData,
          "only the configured MSB-first bits; final-byte low padding is not exposed"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "ProtocolViolation for invalid configuration, byte count, nBytes, or " +
            "markers; emitted bits are not rolled back and recovery requires new cfg"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(8),
      inverse = Some(bitToByteIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-bits" -> maxBits.toString
      )
    )
  }

  def huffmanTreeMsbByteDecoder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxNodes: Int,
      maxBytes: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    treeDecodeConfig(
      symbolBits,
      maxFrameSymbols,
      maxNodes,
      maxBytes,
      frameIdBits
    )
    ModuleContract(
      identity = treeByteDecoderIdentity,
      displayName = "Streamed-tree MSB-first Huffman byte decoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          treeDecodeConfig(
            symbolBits,
            maxFrameSymbols,
            maxNodes,
            maxBytes,
            frameIdBits
          ),
          frameConfiguration,
          "symbol/node/byte bounds and optional exact bitCount; frameId is " +
            "retained internally but is not propagated or compared"
        ),
        PortContract(
          "node",
          PortDirection.Input,
          treeNodeFrame(symbolBits, maxNodes),
          frameConfiguration,
          "ordered forward-child full-binary nodes from a prevalidated tree; " +
            "unique parents, reachability, and unique leaf symbols are caller preconditions"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          entropyByteFrame(maxBytes),
          frameData,
          "one scalar-byte frame with MSB-first codes and zero final padding"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          entropySymbolFrame(symbolBits, maxFrameSymbols),
          frameData,
          "exact configured symbol count with regenerated start/end markers"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "UnsupportedConfig or MalformedStream pulse; a late error may follow " +
            "already accepted output symbols and recovery requires cfg plus tree reload"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(math.min(8, maxFrameSymbols)),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-bytes" -> maxBytes.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "max-nodes" -> maxNodes.toString,
        "symbol-bits" -> symbolBits.toString
      )
    )
  }
}
