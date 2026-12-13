/*
 * ReMoZ | manifest | LsbReservoirContracts
 *
 * Native contracts for the reusable LSB-first field/word reservoir boundary.
 * - Methods: writerMaximumWords, bitField, bitWord.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/**
  * Native contracts for the reusable LSB-first field/word reservoir boundary.
  *
  * The writer erases logical field boundaries while packing a continuous bit
  * stream into physical words. The reader therefore is a conditional inverse:
  * an external parser must issue the authoritative logical read lengths and a
  * final finish request. Matching word widths alone do not reconstruct the
  * original field segmentation.
  */
object LsbReservoirContracts {
  val writerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.lsb-bit-reservoir-writer"
  )
  val readerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.lsb-bit-reservoir-reader"
  )

  val bitFieldSchema = "modularhwcomp.record.lsb-bit-field"
  val bitWordSchema = "modularhwcomp.record.lsb-bit-word"
  val readRequestSchema = "modularhwcomp.record.lsb-bit-read-request"
  val readResponseSchema = "modularhwcomp.record.lsb-bit-read-response"

  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val readControl = PortSemantics(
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

  private def requireCounterCapacity(value: Int, label: String): Unit =
    require(
      value <= Int.MaxValue - 1,
      s"$label exceeds the RTL's safe +1 counter range"
    )

  private def requireWriterParameters(
      maxFieldBits: Int,
      wordBits: Int
  ): Unit = {
    require(maxFieldBits >= 1, "LSB writer maxFieldBits must be positive")
    require(wordBits >= 1, "LSB writer wordBits must be positive")
    requireCounterCapacity(maxFieldBits, "LSB writer maxFieldBits")
    requireCounterCapacity(wordBits, "LSB writer wordBits")
    val capacity = BigInt(maxFieldBits) + BigInt(wordBits) - 1
    require(
      capacity <= Int.MaxValue - 1,
      "LSB writer reservoir capacity exceeds the RTL's safe +1 counter range"
    )
  }

  private def requireReaderParameters(
      maxReadBits: Int,
      wordBits: Int
  ): Unit = {
    require(maxReadBits >= 1, "LSB reader maxReadBits must be positive")
    require(wordBits >= 1, "LSB reader wordBits must be positive")
    requireCounterCapacity(maxReadBits, "LSB reader maxReadBits")
    requireCounterCapacity(wordBits, "LSB reader wordBits")
    val wideCapacity = BigInt(maxReadBits) + BigInt(wordBits)
    val twoWordCapacity = BigInt(wordBits) * 2
    require(
      wideCapacity <= Int.MaxValue - 1,
      "LSB reader wide-field reservoir exceeds the RTL's safe +1 counter range"
    )
    require(
      twoWordCapacity <= Int.MaxValue - 1,
      "LSB reader two-word minimum exceeds the RTL's safe +1 counter range"
    )
  }

  /** Maximum physical words emitted by one accepted field with resident bits. */
  def writerMaximumWords(
      maxFieldBits: Int,
      wordBits: Int
  ): Int = {
    requireWriterParameters(maxFieldBits, wordBits)
    val maximumCombined =
      BigInt(maxFieldBits) + BigInt(wordBits) - 1
    ((maximumCombined + wordBits - 1) / wordBits).toInt
  }

  def bitField(maxFieldBits: Int): PayloadType.Record = {
    require(maxFieldBits >= 1, "LSB field capacity must be positive")
    requireCounterCapacity(maxFieldBits, "LSB field capacity")
    record(
      bitFieldSchema,
      "bit-count-bits" -> countBits(maxFieldBits).toString,
      "bit-count-rule" -> "one-through-max",
      "bit-order" -> "lsb-first",
      "data-bits" -> maxFieldBits.toString,
      "frame-end-bits" -> "1",
      "frame-start-bits" -> "1",
      "framing" -> "start-end-markers",
      "max-field-bits" -> maxFieldBits.toString,
      "unused-high-bits" -> "zero",
      "zero-length-frame" -> "unsupported"
    )
  }

  def bitWord(wordBits: Int): PayloadType.Record = {
    require(wordBits >= 1, "LSB word width must be positive")
    requireCounterCapacity(wordBits, "LSB word width")
    record(
      bitWordSchema,
      "bit-order" -> "lsb-first",
      "data-bits" -> wordBits.toString,
      "frame-end-bits" -> "1",
      "frame-start-bits" -> "1",
      "framing" -> "start-end-markers",
      "nonfinal-count-rule" -> "full-word",
      "terminal-count-rule" -> "one-through-word",
      "terminal-padding" -> "zero-high-bits",
      "valid-count-bits" -> countBits(wordBits).toString,
      "word-bits" -> wordBits.toString,
      "zero-length-frame" -> "unsupported"
    )
  }

  def readRequest(maxReadBits: Int): PayloadType.Record = {
    require(maxReadBits >= 1, "LSB read capacity must be positive")
    requireCounterCapacity(maxReadBits, "LSB read capacity")
    record(
      readRequestSchema,
      "bit-count-bits" -> countBits(maxReadBits).toString,
      "finish-count" -> "zero",
      "finish-flag" -> "true",
      "max-read-bits" -> maxReadBits.toString,
      "normal-count-rule" -> "one-through-max"
    )
  }

  def readResponse(maxReadBits: Int): PayloadType.Record = {
    require(maxReadBits >= 1, "LSB response capacity must be positive")
    requireCounterCapacity(maxReadBits, "LSB response capacity")
    record(
      readResponseSchema,
      "bit-count-bits" -> countBits(maxReadBits).toString,
      "data-bits" -> maxReadBits.toString,
      "finish-count" -> "zero",
      "finish-data" -> "zero",
      "finish-frame-end" -> "true",
      "max-read-bits" -> maxReadBits.toString,
      "normal-frame-end" -> "false",
      "unused-high-bits" -> "zero"
    )
  }

  /**
    * Contract for LsbBitReservoirWriter.
    *
    * Invalid fields are assertion failures rather than recoverable status.
    * Callers must obey the count, zero-high-bit, and marker preconditions.
    */
  def writer(
      maxFieldBits: Int,
      wordBits: Int
  ): ModuleContract = {
    requireWriterParameters(maxFieldBits, wordBits)
    ModuleContract(
      identity = writerIdentity,
      displayName = "LSB-first bounded field-to-word reservoir",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          bitField(maxFieldBits),
          frameData,
          "nonempty framed fields; each count is 1..maxFieldBits, unused high " +
            "data bits are zero, and frameStart is asserted exactly on the first " +
            "field; violations reach assertions and have no recovery guarantee"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          bitWord(wordBits),
          frameData,
          "continuous LSB-first words with no inter-field padding; only the final " +
            "word may be partial, its high padding is zero, and output remains " +
            "stable while stalled"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(writerMaximumWords(maxFieldBits, wordBits)),
      inverse = Some(readerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-field-bits" -> maxFieldBits.toString,
        "word-bits" -> wordBits.toString
      )
    )
  }

  /**
    * Contract for LsbBitReservoirReader.
    *
    * One accepted request produces at most one registered response. Exact
    * inversion additionally requires the external request schedule to consume
    * the authoritative logical bit length before the finish request.
    */
  def reader(
      maxReadBits: Int,
      wordBits: Int
  ): ModuleContract = {
    requireReaderParameters(maxReadBits, wordBits)
    ModuleContract(
      identity = readerIdentity,
      displayName = "Request-scheduled LSB-first word reservoir reader",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          bitWord(wordBits),
          frameData,
          "strict framed words; input has priority over a simultaneous request, " +
            "one logical field may span multiple physical words, including the " +
            "selected 64-bit field/eight-bit word service; " +
            "nonfinal words are full, terminal high padding is zero, and words " +
            "after a terminal marker remain backpressured until finish; for a " +
            "storage-expanded terminal word, finish accepts fewer than wordBits " +
            "of zero residual physical padding, so logical length remains an " +
            "external scheduling responsibility"
        ),
        PortContract(
          "request",
          PortDirection.Input,
          readRequest(maxReadBits),
          readControl,
          "authoritative parser schedule: normal reads consume 1..maxReadBits; " +
            "normal count zero is malformed and a zero-width format section must " +
            "bypass the reservoir; structurally illegal count/finish combinations " +
            "are accepted and rejected immediately without waiting for input; " +
            "a structurally valid finish uses count zero and cannot be accepted " +
            "before a terminal word; " +
            "a storage-expanded terminal word may leave fewer than wordBits zero " +
            "residual bits, which finish treats as physical padding rather than " +
            "authoritative logical data"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          readResponse(maxReadBits),
          frameData,
          "one registered response per successful request, held under stalls; " +
            "normal responses contain the next low-order bits and finish returns " +
            "data/count zero with frameEnd"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          frameError,
          "next-cycle one-shot MalformedStream for invalid words, disclosed " +
            "truncation, illegal read counts, or invalid finish; all frame state " +
            "is cleared and a fresh frame may start during the pulse"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(writerIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-read-bits" -> maxReadBits.toString,
        "word-bits" -> wordBits.toString
      )
    )
  }
}
