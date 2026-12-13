/*
 * ReMoZ | manifest | SparseHuffmanAddressedEntropyContracts
 *
 * Native contract for exact weighted-size scanning through addressed artifacts.
 * - Methods: addressedWeightedBitCount, addressedEntropyScan.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Native contract for exact weighted-size scanning through addressed artifacts. */
object SparseHuffmanAddressedEntropyContracts {
  val counterIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.sparse-huffman-entropy-bit-count-addressed"
  )
  val busySchema = "modularhwcomp.record.busy-flag"

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload = PayloadType.Record(busySchema)

  private def requireParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int,
      frameIdBits: Int
  ): Unit = {
    SparseHuffmanAddressedStorageContracts.artifactDescriptor(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    )
    require(
      maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1,
      "addressed entropy maxCodeBits is outside the safe RTL +1 range"
    )
    require(
      BigInt(maxFrameSymbols) * BigInt(maxCodeEntries) <= Int.MaxValue - 1,
      "addressed entropy frequency accumulator exceeds the safe RTL range"
    )
    require(
      BigInt(maxFrameSymbols) * BigInt(maxCodeBits) <= Int.MaxValue - 1,
      "addressed entropy weighted count exceeds the safe RTL range"
    )
  }

  def addressedWeightedBitCount(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      metadataBits,
      frameIdBits
    )

    val frameMetadata = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )
    val readRequest = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val readResponse = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.InOrder
    )
    val frameData = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )
    val frameError = PortSemantics(
      PortRole.Status,
      TransferProtocol.ValidPulse,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )
    val frameStatus = PortSemantics(
      PortRole.Status,
      TransferProtocol.Combinational,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )

    val histogram = SparseHuffmanAddressedStorageContracts.histogramBeat(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits,
      "store-checked"
    )
    val codebook =
      SparseHuffmanAddressedStorageContracts.localCodebookBeat(
        symbolBits,
        maxCodeEntries,
        maxCodeBits,
        "local-shape-checked"
      )

    ModuleContract(
      identity = counterIdentity,
      displayName = "Addressed sparse-Huffman weighted entropy size",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "descriptor",
          PortDirection.Input,
          SparseHuffmanAddressedStorageContracts.artifactDescriptor(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            metadataBits,
            frameIdBits
          ),
          frameMetadata,
          "one locally validated owner descriptor starts indices zero through " +
            "entryCount-1; symbolOffset and opaque metadata are carried but ignored"
        ),
        PortContract(
          "histogram_read",
          PortDirection.Output,
          SparseHuffmanAddressedStorageContracts.entryReadRequest(
            SparseHuffmanAddressedStorageContracts.entryReadSchema,
            maxCodeEntries,
            "histogram-entry"
          ),
          readRequest,
          "one stable request at the current index, independently held until " +
            "accepted; at most one histogram response is outstanding and a silent " +
            "legal responder has no timeout"
        ),
        PortContract(
          "histogram_in",
          PortDirection.Input,
          histogram,
          readResponse,
          "the sole outstanding indexed response; exact index and markers, " +
            "positive frequency no greater than symbolCount, strict symbol order, " +
            "and the final total are checked"
        ),
        PortContract(
          "codebook_read",
          PortDirection.Output,
          SparseHuffmanAddressedStorageContracts.entryReadRequest(
            SparseHuffmanAddressedStorageContracts.entryReadSchema,
            maxCodeEntries,
            "codebook-entry"
          ),
          readRequest,
          "one stable request at the current index, independently held until " +
            "accepted; at most one codebook response is outstanding and a silent " +
            "legal responder has no timeout"
        ),
        PortContract(
          "codebook_in",
          PortDirection.Input,
          codebook,
          readResponse,
          "the sole outstanding indexed response; exact index and markers, " +
            "bounded nonzero right-aligned length, and histogram-symbol equality " +
            "are checked; prefix-freeness is not required to compute exact size"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          SparseEntropyCostContracts.entropyBitCountResult(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            maxCodeBits,
            frameIdBits
          ),
          frameData,
          "one stable exact sum of frequency times bitLength after every pair " +
            "commits; a held result blocks descriptors and retirement has no " +
            "same-edge replacement"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "registered one-cycle UnsupportedConfig for a bad descriptor or " +
            "ProtocolViolation for a response, pair, or final-total fault; no " +
            "result is emitted and exactly one error pulse is produced; already " +
            "accepted peer responses drain before descriptor recovery, and release " +
            "ownership remains external"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          frameStatus,
          "high while scanning, draining accepted peer responses, or holding " +
            "the result; false during a descriptor-only UnsupportedConfig pulse"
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
        "metadata-bits" -> metadataBits.toString,
        "symbol-bits" -> symbolBits.toString
      )
    )
  }
}

/** Fully native data/control graph for one stored addressed entropy scan. */
object SparseHuffmanAddressedEntropyInstanceGraphs {
  val addressedEntropyScanIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.graph.sparse-huffman-addressed-entropy-scan"
    )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /**
    * Connects descriptor plus the two bidirectional addressed read channels.
    *
    * Loading, tree replay, release ownership, status aggregation, busy policy,
    * and reset remain explicit responsibilities of the parent.
    */
  def addressedEntropyScan(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16,
      useBlockRamHint: Boolean = false,
      useExplicitBlockRam: Boolean = false,
      registerCodebookWrites: Boolean = false
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val store = entry(
      "artifact-store",
      SparseHuffmanAddressedStorageContracts.addressedStore(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        metadataBits,
        frameIdBits,
        useBlockRamHint,
        useExplicitBlockRam,
        registerCodebookWrites
      )
    )
    val counter = entry(
      "entropy-counter",
      SparseHuffmanAddressedEntropyContracts.addressedWeightedBitCount(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        metadataBits,
        frameIdBits
      )
    )

    ModuleInstanceGraph.build(
      addressedEntropyScanIdentity,
      Vector(store, counter),
      Vector(
        ModuleInstanceEdge(
          store.identity, "descriptor", counter.identity, "descriptor"),
        ModuleInstanceEdge(
          counter.identity, "histogram_read",
          store.identity, "histogram_read"),
        ModuleInstanceEdge(
          store.identity, "histogram_out",
          counter.identity, "histogram_in"),
        ModuleInstanceEdge(
          counter.identity, "codebook_read",
          store.identity, "codebook_read"),
        ModuleInstanceEdge(
          store.identity, "codebook_out",
          counter.identity, "codebook_in")
      )
    )
  }
}
