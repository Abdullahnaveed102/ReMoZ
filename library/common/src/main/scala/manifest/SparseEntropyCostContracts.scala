/*
 * ReMoZ | manifest | SparseEntropyCostContracts
 *
 * Native contract for exact sparse-Huffman weighted-size analysis.
 * - Methods: entropyBitCountResult, weightedBitCount.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Native contract for exact sparse-Huffman weighted-size analysis.
  *
  * The counter consumes one canonical histogram and one explicit Huffman
  * codebook with matching frame headers. The records may arrive independently;
  * the result is the exact sum of frequency * bitLength over their aligned
  * active prefixes. No instance graph is declared here because a useful
  * composition must explicitly fork or store the histogram while the codebook
  * is constructed; hiding that fanout would make the graph unimplementable.
  */
object SparseEntropyCostContracts {
  val entropyBitCountIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.sparse-huffman-entropy-bit-count"
  )

  val entropyBitCountResultSchema: String =
    "modularhwcomp.record.sparse-huffman-entropy-bit-count-result"

  private val frameData = PortSemantics(
    PortRole.Data,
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

  private def countBits(maxInclusive: Int): Int = {
    require(maxInclusive >= 1, "counter capacity must be positive")
    Integer.SIZE - Integer.numberOfLeadingZeros(maxInclusive)
  }

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    }
  )

  private def requireParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int
  ): Int = {
    require(symbolBits >= 1, "entropy-count symbolBits must be positive")
    require(
      maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1,
      "entropy-count maxFrameSymbols is outside the safe RTL range"
    )
    require(
      maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSymbols,
      "entropy-count maxCodeEntries must be in 1..maxFrameSymbols"
    )
    require(
      (BigInt(maxCodeEntries) - 1).bitLength <= symbolBits,
      "entropy-count maxCodeEntries exceeds the unsigned symbol alphabet"
    )
    require(
      BigInt(maxCodeEntries) + math.min(8, maxCodeEntries) - 1 <= Int.MaxValue,
      "entropy-count group ceiling exceeds the supported Int range"
    )
    require(
      maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1,
      "entropy-count maxCodeBits is outside the safe RTL range"
    )
    require(frameIdBits >= 1, "entropy-count frameIdBits must be positive")
    val maximum = BigInt(maxFrameSymbols) * BigInt(maxCodeBits)
    require(
      maximum <= Int.MaxValue - 1,
      "entropy-count maximum weighted size exceeds the safe RTL +1 range"
    )
    maximum.toInt
  }

  /** Exact physical result plus the format capacities that give it meaning. */
  def entropyBitCountResult(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    val maxEntropyBits = requireParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )
    record(
      entropyBitCountResultSchema,
      "aggregation-rule" -> "sum-frequency-times-bit-length",
      "bit-count-bits" -> countBits(maxEntropyBits).toString,
      "entry-count-bits" -> countBits(maxCodeEntries).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "max-code-bits" -> maxCodeBits.toString,
      "max-code-entries" -> maxCodeEntries.toString,
      "max-entropy-bits" -> maxEntropyBits.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString
    )
  }

  /** Contract for SparseHuffmanEntropyBitCount. */
  def weightedBitCount(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )
    ModuleContract(
      identity = entropyBitCountIdentity,
      displayName = "Exact sparse-Huffman weighted entropy size",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "histogram",
          PortDirection.Input,
          SparseHuffmanArtifactContracts.sparseHistogram(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            frameIdBits,
            SparseHuffmanArtifactContracts.uncheckedHistogram
          ),
          frameData,
          "one canonical whole-frame histogram with unchecked provenance; active " +
            "ordering, nonzero frequencies, header bounds, and exact frequency " +
            "total are rechecked, while inactive-zero layout remains a typed precondition"
        ),
        PortContract(
          "codebook",
          PortDirection.Input,
          MsbHuffmanContracts.huffmanCodebook(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            maxCodeBits,
            frameIdBits
          ),
          frameData,
          "one independently arriving right-aligned prefix-free codebook with the " +
            "same frameId, symbolCount, entryCount, and symbol-aligned active prefix; " +
            "prefix-freeness remains a typed precondition rather than a runtime check"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          entropyBitCountResult(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            maxCodeBits,
            frameIdBits
          ),
          frameData,
          "one stable exact frameId, symbolCount, entryCount, and weighted bitCount; " +
            "output backpressure blocks both next-frame inputs and retirement does " +
            "not admit a replacement pair on the same edge"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "registered one-cycle ProtocolViolation for checked header, entry, or " +
            "pre-truncation prefix-total faults; partial sums are discarded, no " +
            "result is emitted, and recovery inputs may be accepted during the pulse"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-code-bits" -> maxCodeBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "symbol-bits" -> symbolBits.toString
      )
    )
  }
}
