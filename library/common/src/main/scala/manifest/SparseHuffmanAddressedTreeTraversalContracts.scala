/*
 * ReMoZ | manifest | SparseHuffmanAddressedTreeTraversalContracts
 *
 * Native contract for root-left-right traversal of an addressed creation-order
 * sparse-Huffman tree.
 * - Methods: preorderBeat, preorderTraversal, runtimeValidatedScan.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Native contract for root-left-right traversal of an addressed creation-order
  * sparse-Huffman tree.
  *
  * Runtime traversal validation and trusted-builder operation are deliberately
  * distinct typed modes. The latter cannot consume the generic store's
  * local-shape-only output because disabling the visited bitmap makes unique
  * reachability a producer precondition.
  */
object SparseHuffmanAddressedTreeTraversalContracts {
  val traversalIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.sparse-huffman-tree-preorder-addressed"
  )

  val preorderBeatSchema =
    "modularhwcomp.record.sparse-huffman-tree-preorder-beat"

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private def indexBits(capacity: Int): Int = {
    require(capacity >= 1, "preorder address capacity must be positive")
    math.max(
      1,
      Integer.SIZE - Integer.numberOfLeadingZeros(capacity - 1)
    )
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
      metadataBits: Int,
      frameIdBits: Int
  ): Int = {
    SparseHuffmanAddressedStorageContracts.artifactDescriptor(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    )
    2 * maxCodeEntries - 1
  }

  /**
    * One creation-order node annotated with its root-left-right visit index.
    *
    * Child indices remain physical creation-order addresses. This is not the
    * forward-child node grammar consumed by a streamed Huffman decoder.
    */
  def preorderBeat(
      symbolBits: Int,
      maxCodeEntries: Int
  ): PayloadType.Record = {
    require(symbolBits >= 1, "preorder symbolBits must be positive")
    require(
      maxCodeEntries >= 2 && maxCodeEntries <= Int.MaxValue / 2,
      "preorder code-entry capacity is outside the safe 2*N-1 range"
    )
    val nodes = 2 * maxCodeEntries - 1
    val nodeBits = indexBits(nodes)
    record(
      preorderBeatSchema,
      "child-index-space" -> "creation-order-addresses",
      "marker-bits" -> "2",
      "max-code-entries" -> maxCodeEntries.toString,
      "max-nodes" -> nodes.toString,
      "node-index-bits" -> nodeBits.toString,
      "source-index-bits" -> nodeBits.toString,
      "symbol-bits" -> symbolBits.toString,
      "topology-provenance" -> "connected-full-binary",
      "traversal-order" -> "root-left-right",
      "visit-index-bits" -> nodeBits.toString
    )
  }

  def preorderTraversal(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      metadataBits: Int = 1,
      frameIdBits: Int = 16,
      validateTraversal: Boolean = true
  ): ModuleContract = {
    val nodes = requireParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      metadataBits,
      frameIdBits
    )

    val descriptorSemantics = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )
    val readRequestSemantics = PortSemantics(
      PortRole.Metadata,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Addressed,
      OrderingSemantics.ExplicitAddress
    )
    val readResponseSemantics = PortSemantics(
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

    val inputProvenance =
      if (validateTraversal)
        SparseHuffmanAddressedStorageContracts.localTreeProvenance
      else
        SparseHuffmanAddressedStorageContracts.builderValidatedTreeProvenance
    val treeInput =
      SparseHuffmanAddressedStorageContracts.localTreeBeat(
        symbolBits,
        maxCodeEntries,
        inputProvenance
      )

    ModuleContract(
      identity = traversalIdentity,
      displayName = "Addressed sparse-Huffman creation-order preorder traversal",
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
          descriptorSemantics,
          "one local owner descriptor starts a root-left-right scan; count " +
            "bounds, full-binary node count, root-last, and bounded stateNum " +
            "are checked, while frameId, symbolOffset, and opaque metadata are " +
            "not propagated"
        ),
        PortContract(
          "tree_read",
          PortDirection.Output,
          SparseHuffmanAddressedStorageContracts.entryReadRequest(
            SparseHuffmanAddressedStorageContracts.nodeReadSchema,
            nodes,
            "tree-node"
          ),
          readRequestSemantics,
          "one stable creation-order node address held until accepted; at most " +
            "one response is outstanding, zero-latency valid must remain held " +
            "until the following wait state, and silence has no timeout"
        ),
        PortContract(
          "tree_in",
          PortDirection.Input,
          treeInput,
          readResponseSemantics,
          if (validateTraversal)
            "the sole outstanding local-shape-checked response; exact address, " +
              "address-derived markers, node shape, backward children, repeated " +
              "addresses, stack depth, and complete unique reachability are checked"
          else
            "the sole outstanding builder-validated response; exact address, " +
              "address-derived markers, local node shape, backward children, " +
              "stack depth, and completion remain checked, while unique reachability " +
              "is a typed deterministic-builder precondition"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          preorderBeat(symbolBits, maxCodeEntries),
          frameData,
          "one stable node per root-left-right visit with visit-order markers; " +
            "source and child indices remain creation-order addresses, no descriptor " +
            "identity is carried, and a later topology fault does not roll back " +
            "already accepted prefix beats"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "registered one-cycle UnsupportedConfig for a bad descriptor or " +
            "ProtocolViolation for a response, topology, depth, or completion " +
            "fault; the offending node is not emitted, but an earlier prefix may " +
            "have escaped without frameEnd and must be discarded by the parent"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          frameStatus,
          "high from a valid descriptor through the terminal output transfer or " +
            "abort, including request, response, held output, and stack-pop states; " +
            "false during a descriptor-only UnsupportedConfig pulse"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(nodes),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "metadata-bits" -> metadataBits.toString,
        "symbol-bits" -> symbolBits.toString,
        "validate-traversal" -> validateTraversal.toString
      )
    )
  }
}

/**
  * Fully native store/traversal graph for runtime topology validation.
  *
  * Trusted-builder mode is intentionally absent: the generic store publishes
  * only local-shape provenance and cannot justify disabling repeated-node
  * detection.
  */
object SparseHuffmanAddressedTreeTraversalInstanceGraphs {
  val runtimeValidatedScanIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.graph.sparse-huffman-addressed-preorder-runtime-validated"
    )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  def runtimeValidatedScan(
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
    val traversal = entry(
      "tree-traversal",
      SparseHuffmanAddressedTreeTraversalContracts.preorderTraversal(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        metadataBits,
        frameIdBits,
        validateTraversal = true
      )
    )

    ModuleInstanceGraph.build(
      runtimeValidatedScanIdentity,
      Vector(store, traversal),
      Vector(
        ModuleInstanceEdge(
          store.identity,
          "descriptor",
          traversal.identity,
          "descriptor"
        ),
        ModuleInstanceEdge(
          traversal.identity,
          "tree_read",
          store.identity,
          "tree_read"
        ),
        ModuleInstanceEdge(
          store.identity,
          "tree_out",
          traversal.identity,
          "tree_in"
        )
      )
    )
  }
}
