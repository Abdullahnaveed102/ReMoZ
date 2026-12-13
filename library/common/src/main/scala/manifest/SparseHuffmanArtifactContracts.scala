/*
 * ReMoZ | manifest | SparseHuffmanArtifactContracts
 *
 * Native contracts for the reusable sparse-Huffman artifact construction path.
 * - Methods: treeNodeCapacity, sparseHistogram, creationOrderTree.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Native contracts for the reusable sparse-Huffman artifact construction path.
  *
  * This path uses a whole-frame sparse histogram, a leaves-first tree in node
  * creation order, and an explicit prefix codebook. The tree record is not the
  * forward-child streamed-node grammar consumed by HuffmanTreeMsbByteDecoder.
  *
  * Validation provenance is part of the histogram payload. An unchecked
  * candidate may enter the iterative validator or a self-checking tree builder;
  * only a validated record may enter a builder whose duplicate check is
  * disabled.
  */
object SparseHuffmanArtifactContracts {
  val histogramValidatorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.bounded-sparse-histogram-record-validator"
  )
  val treeBuilderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.bounded-sparse-huffman-tree-builder-iterative"
  )
  val parentTableIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.huffman-tree-to-codebook-parent-table"
  )
  val artifactBuilderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.bounded-sparse-huffman-build-artifact-builder-iterative-validated"
  )

  val sparseHistogramSchema =
    "modularhwcomp.record.sparse-symbol-histogram"
  val creationOrderTreeSchema =
    "modularhwcomp.record.huffman-tree-creation-order"

  val uncheckedHistogram = "unchecked-candidate"
  val validatedHistogram = "validated-canonical"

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
  private val unorderedFrameError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.Unordered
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

  def treeNodeCapacity(maxCodeEntries: Int): Int = {
    require(maxCodeEntries >= 1, "maximum code-entry capacity must be positive")
    require(
      maxCodeEntries <= Int.MaxValue / 2,
      "maximum code-entry capacity exceeds the RTL's safe 2*N-1 node range"
    )
    2 * maxCodeEntries - 1
  }

  private def requireArtifactParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int
  ): Unit = {
    require(symbolBits >= 1, "sparse-Huffman symbolBits must be positive")
    require(
      symbolBits <= Int.MaxValue - 1,
      "sparse-Huffman symbolBits exceeds the RTL's safe +1 stateNum width"
    )
    require(
      maxFrameSymbols >= 1,
      "sparse-Huffman maxFrameSymbols must be positive"
    )
    require(
      maxCodeEntries >= 1,
      "sparse-Huffman maxCodeEntries must be positive"
    )
    require(
      maxCodeEntries <= maxFrameSymbols,
      "sparse-Huffman maxCodeEntries cannot exceed maxFrameSymbols"
    )
    require(
      (BigInt(maxCodeEntries) - 1).bitLength <= symbolBits,
      "sparse-Huffman maxCodeEntries exceeds the symbol alphabet"
    )
    require(frameIdBits >= 1, "sparse-Huffman frameIdBits must be positive")
    requireCounterCapacity(maxFrameSymbols, "sparse-Huffman maxFrameSymbols")
    requireCounterCapacity(maxCodeEntries, "sparse-Huffman maxCodeEntries")
    val maxNodes = treeNodeCapacity(maxCodeEntries)
    requireCounterCapacity(maxNodes, "sparse-Huffman tree-node capacity")
  }

  private def requireCodeParameters(maxCodeBits: Int): Unit = {
    require(maxCodeBits >= 1, "sparse-Huffman maxCodeBits must be positive")
    requireCounterCapacity(maxCodeBits, "sparse-Huffman maxCodeBits")
  }

  /**
    * Exact physical sparse-histogram record.
    *
    * The validation label is intentionally type-critical. It records whether
    * the active-prefix, ordering, nonzero-frequency, inactive-zero, and
    * frequency-sum invariants have already been checked.
    */
  def sparseHistogram(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int,
      validation: String
  ): PayloadType.Record = {
    requireArtifactParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )
    require(
      Set(uncheckedHistogram, validatedHistogram).contains(validation),
      s"unsupported sparse-histogram validation provenance '$validation'"
    )
    record(
      sparseHistogramSchema,
      "active-entry-frequency" -> "nonzero",
      "active-entry-layout" -> "active-prefix",
      "active-entry-order" -> "strict-symbol-ascending",
      "entry-count-bits" -> countBits(maxCodeEntries).toString,
      "frame-id-bits" -> frameIdBits.toString,
      "frequency-bits" -> countBits(maxFrameSymbols).toString,
      "frequency-sum-rule" -> "equals-symbol-count",
      "inactive-entry-layout" -> "all-zero",
      "max-code-entries" -> maxCodeEntries.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "symbol-bits" -> symbolBits.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString,
      "validation" -> validation
    )
  }

  /**
    * Leaves-first deterministic Huffman tree in creation order.
    *
    * Leaves occupy the active prefix in strictly increasing symbol order.
    * Internal nodes follow in merge-creation order, every child index is less
    * than its parent index, and the final active node is the root.
    */
  def creationOrderTree(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    requireArtifactParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )
    val maxNodes = treeNodeCapacity(maxCodeEntries)
    record(
      creationOrderTreeSchema,
      "child-index-rule" -> "less-than-parent",
      "frame-id-bits" -> frameIdBits.toString,
      "inactive-node-layout" -> "all-zero",
      "internal-node-layout" -> "creation-order-after-leaves",
      "leaf-layout" -> "sorted-symbol-active-prefix",
      "max-code-entries" -> maxCodeEntries.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "max-nodes" -> maxNodes.toString,
      "node-count-bits" -> countBits(maxNodes).toString,
      "node-index-bits" -> indexBits(maxNodes).toString,
      "node-left-index-bits" -> indexBits(maxNodes).toString,
      "node-left-valid-bits" -> "1",
      "node-right-index-bits" -> indexBits(maxNodes).toString,
      "node-right-valid-bits" -> "1",
      "node-terminal-bits" -> "1",
      "root-layout" -> "last-active-node",
      "state-num-bits" -> (symbolBits + 1).toString,
      "state-num-rule" -> "symbol-range-plus-two",
      "symbol-bits" -> symbolBits.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString,
      "symbol-offset-rule" -> "first-leaf-symbol",
      "tie-break" -> "frequency-then-creation-index",
      "topology" -> "deterministic-full-binary"
    )
  }

  private def artifactParameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int,
      extras: (String, String)*
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      (Seq(
        "frame-id-bits" -> frameIdBits.toString,
        "max-code-entries" -> maxCodeEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "symbol-bits" -> symbolBits.toString
      ) ++ extras): _*
    )

  /** Contract for BoundedSparseHistogramRecordValidator. */
  def histogramRecordValidator(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireArtifactParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )
    ModuleContract(
      identity = histogramValidatorIdentity,
      displayName = "Iterative sparse-Huffman histogram-record validator",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          sparseHistogram(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            frameIdBits,
            uncheckedHistogram
          ),
          frameData,
          "one whole-frame candidate; malformed active ordering, zero active " +
            "frequency, nonzero inactive lanes, count bounds, or sum are accepted " +
            "for checking but never forwarded"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          sparseHistogram(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            frameIdBits,
            validatedHistogram
          ),
          frameData,
          "the unchanged record after exactly maxCodeEntries iterative checks; " +
            "the held output blocks admission of the next frame"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "delayed one-cycle MalformedStream pulse with no output; the next " +
            "candidate may be accepted after the fixed validation pass"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = artifactParameters(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        frameIdBits
      )
    )
  }

  /** Contract for BoundedSparseHuffmanTreeBuilderIterative. */
  def iterativeTreeBuilder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      frameIdBits: Int = 16,
      validateInput: Boolean = true
  ): ModuleContract = {
    requireArtifactParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )
    val inputValidation =
      if (validateInput) uncheckedHistogram else validatedHistogram
    ModuleContract(
      identity = treeBuilderIdentity,
      displayName = "Stable iterative sparse-Huffman tree builder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          sparseHistogram(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            frameIdBits,
            inputValidation
          ),
          frameData,
          if (validateInput)
            "unchecked candidate validated combinationally on acceptance before " +
              "the iterative build"
          else
            "prevalidated canonical histogram; disabling the duplicate check is " +
              "safe only behind a contract-compatible validator or trusted producer"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          creationOrderTree(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            frameIdBits
          ),
          frameData,
          "deterministic leaves-first full-binary tree using stable " +
            "(frequency, creation-index) minimum selection; held until accepted"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          if (validateInput)
            "same-cycle MalformedStream pulse for a rejected input; no tree is emitted"
          else
            "no ordinary error for contract-valid input; violating the prevalidated " +
              "histogram precondition can reach internal assertions or invalid indexing"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = artifactParameters(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        frameIdBits,
        "validate-input" -> validateInput.toString
      )
    )
  }

  /** Contract for HuffmanTreeToCodebookParentTable. */
  def parentTableCodebook(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      validateInput: Boolean = true
  ): ModuleContract = {
    requireArtifactParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )
    requireCodeParameters(maxCodeBits)
    ModuleContract(
      identity = parentTableIdentity,
      displayName = "Parent-table Huffman tree-to-codebook converter",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          creationOrderTree(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            frameIdBits
          ),
          frameData,
          if (validateInput)
            "canonical builder tree with redundant header and lane checks enabled; " +
              "those checks do not replace the unique-parent, reachability, root-last, " +
              "or deterministic-builder preconditions encoded by this payload"
          else
            "canonical tree from the deterministic builder; all duplicate header " +
              "and lane checks are intentionally external"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          MsbHuffmanContracts.huffmanCodebook(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            maxCodeBits,
            frameIdBits
          ),
          frameData,
          "one explicit right-aligned prefix-free codebook in leaf/symbol order; " +
            "the one-symbol case uses code zero with bit length one"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "same-cycle MalformedStream for checked header/lane failures or delayed " +
            "CapacityExceeded when a leaf depth exceeds maxCodeBits; an accepted " +
            "tree is not rolled back and no partial codebook is published"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = artifactParameters(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        frameIdBits,
        "max-code-bits" -> maxCodeBits.toString,
        "validate-input" -> validateInput.toString
      )
    )
  }

  /**
    * Contract for BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated.
    *
    * The public tree is accepted atomically with the selected converter's tree
    * input. A parent that ignores tree.ready can therefore deadlock codebook
    * production even when it only intends to consume the codebook.
    */
  def validatedArtifactBuilder(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int,
      frameIdBits: Int = 16,
      useParentTableConverter: Boolean = false,
      trustCanonicalHistogram: Boolean = false
  ): ModuleContract = {
    requireArtifactParameters(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )
    requireCodeParameters(maxCodeBits)
    if (!useParentTableConverter) {
      require(
        maxCodeBits >= math.max(1, maxCodeEntries - 1),
        "the baseline tree-to-codebook converter requires maxCodeBits >= " +
          "max(1, maxCodeEntries-1); select the parent-table converter for " +
          "a smaller runtime-checked code bound"
      )
    }
    val inputValidation =
      if (trustCanonicalHistogram) validatedHistogram else uncheckedHistogram
    ModuleContract(
      identity = artifactBuilderIdentity,
      displayName = "Validated iterative sparse-Huffman tree/codebook builder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          sparseHistogram(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            frameIdBits,
            inputValidation
          ),
          frameData,
          if (trustCanonicalHistogram)
            "trusted canonical producer record; the iterative validator is absent " +
              "and violating this precondition can reach internal assertions"
          else
            "unchecked whole-frame record admitted through the iterative validator"
        ),
        PortContract(
          "codebook",
          PortDirection.Output,
          MsbHuffmanContracts.huffmanCodebook(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            maxCodeBits,
            frameIdBits
          ),
          frameData,
          "explicit codebook from the selected baseline or parent-table converter; " +
            "it may appear after the public tree has already been accepted"
        ),
        PortContract(
          "tree",
          PortDirection.Output,
          creationOrderTree(
            symbolBits,
            maxFrameSymbols,
            maxCodeEntries,
            frameIdBits
          ),
          frameData,
          "public deterministic tree forked atomically into the converter; tree.ready " +
            "must participate even when only the codebook is otherwise needed"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          unorderedFrameError,
          "untagged priority-multiplexed child status pulse; overlapped frames can " +
            "report out of input order and simultaneous child failures coalesce, so " +
            "a parent requiring one-to-one association must serialize admission; a " +
            "late converter depth error may follow an accepted tree without rollback"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(2),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = artifactParameters(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        frameIdBits,
        "max-code-bits" -> maxCodeBits.toString,
        "trust-canonical-histogram" -> trustCanonicalHistogram.toString,
        "use-parent-table-converter" -> useParentTableConverter.toString
      )
    )
  }
}
