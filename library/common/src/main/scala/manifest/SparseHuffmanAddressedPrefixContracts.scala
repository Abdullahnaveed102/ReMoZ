/*
 * ReMoZ | manifest | SparseHuffmanAddressedPrefixContracts
 *
 * Native contract for addressed codebook replay followed by exact encoding.
 * - Methods: prefixEncoderReadClient, checkedPrefixEncode.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Native contract for addressed codebook replay followed by exact encoding. */
object SparseHuffmanAddressedPrefixContracts {
  val clientIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.sparse-huffman-prefix-encoder-read-client"
  )
  val busySchema = "modularhwcomp.record.busy-flag"
  val trustedCodebookProvenance = "producer-validated-prefix-free"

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
  ): Int = {
    require(
      symbolBits >= 1 && symbolBits <= 8,
      "addressed prefix client supports symbolBits from 1 through 8"
    )
    SparseHuffmanAddressedStorageContracts.artifactDescriptor(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    )
    require(
      BigInt(1) + BigInt(maxCodeBits).bitLength + BigInt(maxCodeBits) <=
        Int.MaxValue,
      "addressed code-table payload width exceeds the supported Int range"
    )
    MsbHuffmanContracts.encodedBitCapacity(maxFrameSymbols, maxCodeBits)
  }

  def prefixEncoderReadClient(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16,
      validateCodebook: Boolean = false
  ): ModuleContract = {
    val maxBits = requireParameters(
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

    val codebookProvenance =
      if (validateCodebook) "local-shape-checked"
      else trustedCodebookProvenance

    ModuleContract(
      identity = clientIdentity,
      displayName = "Addressed sparse-Huffman prefix encoder read client",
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
          "one locally validated owner descriptor; nonzero bounded counts, " +
            "entryCount <= symbolCount, full-binary node count, and root-last " +
            "are checked again; frameId is passed to the child but is neither " +
            "compared nor propagated, while symbolOffset, stateNum, and metadata " +
            "are ignored"
        ),
        PortContract(
          "codebook_in",
          PortDirection.Input,
          SparseHuffmanAddressedStorageContracts.localCodebookBeat(
            symbolBits,
            maxCodeEntries,
            maxCodeBits,
            codebookProvenance
          ),
          readResponse,
          if (validateCodebook)
            "the sole response to a previously accepted request; exact index and " +
              "markers, bounded nonzero right-aligned code, duplicate symbols, " +
              "and prefix-freeness are checked before symbol admission"
          else
            "the sole response to a previously accepted request from a statically " +
              "trusted prefix-free producer; exact index and markers, bounded " +
              "nonzero right-aligned code, and duplicate symbols are still checked, " +
              "but prefix-freeness is not checked in RTL"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          MsbHuffmanContracts.entropySymbolFrame(
            symbolBits, maxFrameSymbols),
          frameData,
          "exactly descriptor.symbolCount marked symbols, all present in the " +
            "loaded codebook; early silence and a silent addressed responder have " +
            "no timeout"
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
          "stable sequential addresses zero through entryCount-1 with at most one " +
            "outstanding request; a response cannot transfer on the request " +
            "acceptance edge, and a request accepted with a delayed child fault " +
            "must drain before that fault is reported"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          MsbHuffmanContracts.entropyBitFrame(maxBits),
          frameData,
          "right-aligned codewords emitted one stable bit per transfer, most-" +
            "significant bit first; a later malformed symbol does not roll back " +
            "bits already accepted"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "registered one-cycle UnsupportedConfig for a bad descriptor or " +
            "codebook and ProtocolViolation for a bad response or symbol; a child " +
            "fault with an accepted addressed read is held pending, without a " +
            "timeout, until that response drains; a clean descriptor may transfer " +
            "during a descriptor-only error pulse, whereas response and child faults " +
            "block admission through their error pulse and reopen it on the following " +
            "cycle"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          frameStatus,
          "high after a valid descriptor transfer through final-bit retirement, " +
            "including an indefinite source wait or pending-response error drain; " +
            "low during registered error pulses and no store release is performed"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(maxCodeBits),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-code-bits" -> maxCodeBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "metadata-bits" -> metadataBits.toString,
        "symbol-bits" -> symbolBits.toString,
        "validate-codebook" -> validateCodebook.toString
      )
    )
  }
}

/** Checked-mode graph for one generic addressed store and its read client. */
object SparseHuffmanAddressedPrefixInstanceGraphs {
  val checkedPrefixEncodeIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.graph.sparse-huffman-addressed-prefix-encode-checked"
    )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /**
    * Connects descriptor and both directions of the codebook read channel.
    *
    * Only checked mode is exposed here: a generic store does not prove the
    * prefix-free provenance required by the trusted implementation mode.
    * Loading, release, symbols, encoded bits, and status remain external.
    */
  def checkedPrefixEncode(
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
    val client = entry(
      "prefix-read-client",
      SparseHuffmanAddressedPrefixContracts.prefixEncoderReadClient(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        maxCodeBits,
        metadataBits,
        frameIdBits,
        validateCodebook = true
      )
    )

    ModuleInstanceGraph.build(
      checkedPrefixEncodeIdentity,
      Vector(store, client),
      Vector(
        ModuleInstanceEdge(
          store.identity, "descriptor", client.identity, "descriptor"),
        ModuleInstanceEdge(
          client.identity, "codebook_read",
          store.identity, "codebook_read"),
        ModuleInstanceEdge(
          store.identity, "codebook_out",
          client.identity, "codebook_in")
      )
    )
  }
}
