/*
 * ReMoZ | manifest | SparseHistogramContracts
 *
 * Native contracts for the whole-record sparse-histogram architectures.
 * - Methods: config, iterative, pipelined.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Native contracts for the whole-record sparse-histogram architectures.
  *
  * Both implementations accept the same bounded symbol grammar and publish the
  * same canonical whole-frame record.  Their implementation identities remain
  * distinct because their reservation schedules and error timing are observably
  * different; neither distinction is encoded into the shared record payload.
  */
object SparseHistogramContracts {
  val iterativeIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.bounded-sparse-symbol-histogram-iterative"
  )
  val pipelinedIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.bounded-sparse-symbol-histogram-pipelined"
  )
  val groupedIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.bounded-sparse-symbol-histogram-grouped"
  )

  val configSchema: String =
    "modularhwcomp.record.sparse-symbol-histogram-config"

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
      maxEntries: Int,
      frameIdBits: Int
  ): Unit = {
    require(symbolBits >= 1, "sparse-histogram symbolBits must be positive")
    require(
      maxFrameSymbols >= 1,
      "sparse-histogram maxFrameSymbols must be positive"
    )
    require(
      maxFrameSymbols <= Int.MaxValue - 1,
      "sparse-histogram maxFrameSymbols exceeds the RTL's safe +1 range"
    )
    require(
      maxEntries >= 1 && maxEntries <= maxFrameSymbols,
      "sparse-histogram maxEntries must be in 1..maxFrameSymbols"
    )
    require(
      (BigInt(maxEntries) - 1).bitLength <= symbolBits,
      "sparse-histogram maxEntries exceeds the unsigned symbol alphabet"
    )
    require(frameIdBits >= 1, "sparse-histogram frameIdBits must be positive")
  }

  /**
    * Exact physical configuration record.
    *
    * Symbol width and dictionary capacity constrain the module instance but do
    * not add wires to SparseSymbolHistogramConfig, so they are deliberately
    * absent from this payload and remain elaboration parameters.
    */
  def config(
      maxFrameSymbols: Int,
      frameIdBits: Int
  ): PayloadType.Record = {
    require(
      maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1,
      "sparse-histogram configuration capacity is outside the safe RTL range"
    )
    require(frameIdBits >= 1, "sparse-histogram frameIdBits must be positive")
    record(
      configSchema,
      "frame-id-bits" -> frameIdBits.toString,
      "max-frame-symbols" -> maxFrameSymbols.toString,
      "symbol-count-bits" -> countBits(maxFrameSymbols).toString
    )
  }

  private def parameters(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      frameIdBits: Int,
      extras: (String, String)*
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      (Seq(
        "frame-id-bits" -> frameIdBits.toString,
        "max-entries" -> maxEntries.toString,
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "symbol-bits" -> symbolBits.toString
      ) ++ extras): _*
    )

  /** Contract for BoundedSparseSymbolHistogramIterative. */
  def iterative(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireParameters(
      symbolBits,
      maxFrameSymbols,
      maxEntries,
      frameIdBits
    )
    ModuleContract(
      identity = iterativeIdentity,
      displayName = "Iterative canonical sparse-symbol histogram",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          config(maxFrameSymbols, frameIdBits),
          frameConfiguration,
          s"nonempty symbolCount in 1..$maxFrameSymbols plus frame identity; " +
            s"acceptance starts an exact $maxEntries-cycle lane clear and input " +
            "silence after configuration has no timeout"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          MsbHuffmanContracts.entropySymbolFrame(
            symbolBits,
            maxFrameSymbols
          ),
          frameData,
          "exactly the configured number of symbols with start only at index zero " +
            "and end only at the final index; a held symbol is scanned against " +
            "one registered dictionary lane at a time, so reservation is " +
            "data-dependent rather than a fixed initiation interval"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          SparseHuffmanArtifactContracts.sparseHistogram(
            symbolBits,
            maxFrameSymbols,
            maxEntries,
            frameIdBits,
            SparseHuffmanArtifactContracts.uncheckedHistogram
          ),
          frameData,
          "one exact whole-frame histogram with strictly ascending distinct " +
            "symbols, nonzero active frequencies summing to symbolCount, and " +
            "canonical zero inactive lanes; source sequence order is intentionally lost"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "registered one-cycle UnsupportedConfig, ProtocolViolation, or " +
            "CapacityExceeded pulse after the offending transfer or completed " +
            "scan; no record is emitted, partial state is discarded, and a clean " +
            "configuration may be accepted during the pulse"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        symbolBits,
        maxFrameSymbols,
        maxEntries,
        frameIdBits
      )
    )
  }

  /** Contract for BoundedSparseSymbolHistogramPipelined. */
  def pipelined(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      frameIdBits: Int = 16,
      useOneHotMatchCommit: Boolean = false
  ): ModuleContract = {
    requireParameters(
      symbolBits,
      maxFrameSymbols,
      maxEntries,
      frameIdBits
    )
    ModuleContract(
      identity = pipelinedIdentity,
      displayName = "Two-phase canonical sparse-symbol histogram",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          config(maxFrameSymbols, frameIdBits),
          frameConfiguration,
          s"nonempty symbolCount in 1..$maxFrameSymbols plus frame identity; " +
            "all lanes clear atomically on acceptance, input opens the following " +
            "cycle, and post-configuration silence has no timeout"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          MsbHuffmanContracts.entropySymbolFrame(
            symbolBits,
            maxFrameSymbols
          ),
          frameData,
          "exactly the configured number of correctly marked symbols; lookup and " +
            "registered commit give an exact unstalled initiation interval of two " +
            "cycles in both binary-index and one-hot commit modes"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          SparseHuffmanArtifactContracts.sparseHistogram(
            symbolBits,
            maxFrameSymbols,
            maxEntries,
            frameIdBits,
            SparseHuffmanArtifactContracts.uncheckedHistogram
          ),
          frameData,
          "the same exact canonical whole-frame histogram as the iterative " +
            "architecture; output remains stable under backpressure and retirement " +
            "cannot accept a new configuration on the same edge"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "same-transfer one-cycle UnsupportedConfig, ProtocolViolation, or " +
            "CapacityExceeded pulse; capacity has priority over a simultaneous " +
            "marker fault, partial state is discarded, and cfg reopens next cycle"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        symbolBits,
        maxFrameSymbols,
        maxEntries,
        frameIdBits,
        "use-one-hot-match-commit" -> useOneHotMatchCommit.toString
      )
    )
  }

  /** Contract for BoundedSparseSymbolHistogramGrouped. */
  def grouped(
      symbolBits: Int,
      maxFrameSymbols: Int,
      maxEntries: Int,
      groupSize: Int,
      frameIdBits: Int = 16
  ): ModuleContract = {
    requireParameters(
      symbolBits,
      maxFrameSymbols,
      maxEntries,
      frameIdBits
    )
    require(groupSize >= 2, "grouped sparse-histogram groupSize must be >= 2")
    require(
      (groupSize & (groupSize - 1)) == 0,
      "grouped sparse-histogram groupSize must be a power of two"
    )
    require(
      groupSize < maxEntries && maxEntries % groupSize == 0,
      "grouped sparse-histogram groupSize must divide and be smaller than maxEntries"
    )
    ModuleContract(
      identity = groupedIdentity,
      displayName = "Grouped-lookup canonical sparse-symbol histogram",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          config(maxFrameSymbols, frameIdBits),
          frameConfiguration,
          s"nonempty symbolCount in 1..$maxFrameSymbols plus frame identity; " +
            "active-lane count resets on acceptance without a multi-cycle lane " +
            "clear, input opens the following cycle, and silence has no timeout"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          MsbHuffmanContracts.entropySymbolFrame(
            symbolBits,
            maxFrameSymbols
          ),
          frameData,
          s"exactly the configured number of correctly marked symbols; the first " +
            s"$groupSize lanes are searched on acceptance, each later group costs " +
            "one lookup cycle, and sorted insertion shifts one registered entry " +
            "through explicit read/write states, so reservation is data-dependent"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          SparseHuffmanArtifactContracts.sparseHistogram(
            symbolBits,
            maxFrameSymbols,
            maxEntries,
            frameIdBits,
            SparseHuffmanArtifactContracts.uncheckedHistogram
          ),
          frameData,
          "the same exact canonical whole-frame histogram as the iterative and " +
            "two-phase architectures; inactive lanes are canonical zero and the " +
            "held record remains stable until retirement"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "registered one-cycle UnsupportedConfig, ProtocolViolation, or " +
            "CapacityExceeded pulse after the offending transfer or completed " +
            "group scan; no record is emitted, partial state is discarded, and " +
            "a clean configuration may be accepted during the pulse"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(
        symbolBits,
        maxFrameSymbols,
        maxEntries,
        frameIdBits,
        "group-size" -> groupSize.toString
      )
    )
  }
}
