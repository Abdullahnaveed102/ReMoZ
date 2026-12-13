/*
 * ReMoZ | manifest | CcsdsPreprocessorContract
 *
 * Define the CCSDS 121 input mapping and its inverse.
 * - Bind the mapped sample and option costs to their payload types.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.RiceRawBlockOptionCostWidths

/**
  * Candidate native contracts and the reciprocal data graph for the reusable
  * CCSDS 121 sample-preprocessor slice.
  *
  * These contracts are intentionally typed by the source integer format.  The
  * CCSDS mapped stream is always UInt(n), while the intermediate Unit-Delay
  * reference/error stream is SInt(n+1).  No equal-width bit cast or implicit
  * signedness change is hidden by the graph.
  */
object CcsdsPreprocessorContracts {
  val unitDelayEncoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.prediction.unit-delay-prediction-error-encoder")
  val unitDelayDecoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.prediction.unit-delay-prediction-error-decoder")
  val boundaryMapperIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.ccsds-boundary-error-mapper")
  val boundaryUnmapperIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.quantization.ccsds-boundary-error-unmapper")
  val optionCostAnalyzerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.rice-raw-block-option-cost-analyzer")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.ccsds-unit-delay-preprocessor-round-trip")
  val optionAnalysisPathIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.ccsds-unit-delay-option-analysis-path")

  val optionCostResultSchema: String =
    "modularhwcomp.record.rice-raw-block-option-cost-result"

  private val frameData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )
  private val frameError = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.ValidPulse,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.Unordered
  )
  private val frameStatus = PortSemantics(
    role = PortRole.Status,
    transfer = TransferProtocol.Combinational,
    boundary = BoundarySemantics.Frame,
    ordering = OrderingSemantics.InOrder
  )

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private def requireInteger(format: ScalarFormat): ScalarFormat.IntegerFormat = {
    require(format != null, "CCSDS preprocessor format cannot be null")
    format match {
      case integer: ScalarFormat.IntegerFormat
          if integer.storageBits >= 2 && integer.storageBits <= 32 => integer
      case integer: ScalarFormat.IntegerFormat =>
        throw new IllegalArgumentException(
          s"CCSDS preprocessor integer width must be from 2 through 32, not " +
            integer.canonicalName)
      case _ =>
        throw new IllegalArgumentException(
          s"CCSDS preprocessor requires UInt or SInt, not " +
            format.canonicalName)
    }
  }

  private def samplePayload(
      format: ScalarFormat.IntegerFormat
  ): PayloadType.Scalar = PayloadType.Scalar(
    format,
    envelope = ScalarEnvelope.FramedSampleBeat
  )

  private def sourceParameter(
      format: ScalarFormat.IntegerFormat
  ): Vector[RecordParameterBinding] = Vector(
    RecordParameterBinding("source-format", format.canonicalName)
  )

  private def errorPayload(
      format: ScalarFormat.IntegerFormat
  ): PayloadType.FramedNumericRecord = PayloadType.FramedNumericRecord(
    schemaIdentity = "modularhwcomp.record.unit-delay-prediction-error",
    laneFields = Vector(
      NumericRecordField("code", ScalarFormat.SInt(format.storageBits + 1))
    ),
    lanes = 1,
    parameters = sourceParameter(format)
  )

  def mappedPayload(
      format: ScalarFormat.IntegerFormat
  ): PayloadType.FramedNumericRecord = PayloadType.FramedNumericRecord(
    schemaIdentity = "modularhwcomp.record.ccsds-boundary-mapped-error",
    laneFields = Vector(
      NumericRecordField("code", ScalarFormat.UInt(format.storageBits))
    ),
    lanes = 1,
    parameters = sourceParameter(format)
  )

  private def parameters(
      format: ScalarFormat.IntegerFormat
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> format.canonicalName,
      "lanes" -> "1"
    )

  private def record(
      schema: String,
      bindings: (String, String)*
  ): PayloadType.Record = PayloadType.Record(
    schema,
    bindings.toVector.sortBy(_._1).map { case (name, value) =>
      RecordParameterBinding(name, value)
    }
  )

  /** Exact scalar cost decision emitted after one framed coding block. */
  def optionCostResult(
      format: ScalarFormat,
      maxBlockSamples: Int,
      maxSplitK: Int,
      optionIdBits: Int
  ): PayloadType.Record = {
    val integer = requireInteger(format)
    RiceRawBlockOptionCostWidths.requireParameters(
      integer.storageBits, maxBlockSamples, maxSplitK, optionIdBits)
    val countBits = RiceRawBlockOptionCostWidths.countBits(maxBlockSamples)
    val kBits = RiceRawBlockOptionCostWidths.splitParameterBits(maxSplitK)
    val costBits = RiceRawBlockOptionCostWidths.costBits(
      integer.storageBits, maxBlockSamples, optionIdBits)
    record(
      optionCostResultSchema,
      "cost-bits" -> costBits.toString,
      "field-00" -> s"sample-count-uint$countBits",
      "field-01" -> s"mapped-count-uint$countBits",
      "field-02" -> s"raw-bits-uint$costBits",
      "field-03" -> s"best-split-bits-uint$costBits",
      "field-04" -> s"selected-bits-uint$costBits",
      "field-05" -> "selected-raw-uint1",
      "field-06" -> s"selected-k-uint$kBits",
      "first-code-rule" -> "uncoded-reference-excluded-from-mapped-count",
      "format" -> integer.canonicalName,
      "max-block-samples" -> maxBlockSamples.toString,
      "max-split-k" -> maxSplitK.toString,
      "option-id-bits" -> optionIdBits.toString,
      "raw-cost-formula" ->
        "option-id-bits-plus-sample-bits-plus-mapped-count-times-sample-bits",
      "raw-tie-rule" -> "raw-wins-equality-with-best-split",
      "selected-k-raw-rule" -> "canonical-zero",
      "split-cost-formula" ->
        "option-id-bits-plus-sample-bits-plus-sum-value-shr-k-plus-one-plus-k",
      "split-tie-rule" -> "smallest-k"
    )
  }

  /** Contract for `UnitDelayPredictionErrorEncoder`. */
  def unitDelayEncoder(format: ScalarFormat): ModuleContract = {
    val integer = requireInteger(format)
    ModuleContract(
      identity = unitDelayEncoderIdentity,
      displayName = "Framed integer Unit-Delay prediction-error encoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, samplePayload(integer), frameData,
          "one active UInt or SInt sample per beat; frameStart identifies the " +
            "absolute block reference and framing is an asserted producer precondition"
        ),
        PortContract(
          "out", PortDirection.Output, errorPayload(integer), frameData,
          "the sign- or zero-extended absolute first sample followed by exact " +
            "current-minus-previous signed errors; counts and markers are preserved, " +
            "and a stalled registered result is stable"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(unitDelayDecoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(integer)
    )
  }

  /** Contract for `UnitDelayPredictionErrorDecoder`. */
  def unitDelayDecoder(format: ScalarFormat): ModuleContract = {
    val integer = requireInteger(format)
    ModuleContract(
      identity = unitDelayDecoderIdentity,
      displayName = "Framed integer Unit-Delay prediction-error reconstructor",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, errorPayload(integer), frameData,
          "one canonical absolute-reference or prediction-error code per beat; " +
            "framing, extension, and in-range reconstruction are asserted " +
            "producer-domain preconditions"
        ),
        PortContract(
          "out", PortDirection.Output, samplePayload(integer), frameData,
          "the exact reconstructed UInt or SInt sample with counts and markers " +
            "preserved; state changes only on an accepted transfer"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(unitDelayEncoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(integer)
    )
  }

  /** Contract for `CcsdsPredictionErrorMapper`. */
  def boundaryMapper(format: ScalarFormat): ModuleContract = {
    val integer = requireInteger(format)
    ModuleContract(
      identity = boundaryMapperIdentity,
      displayName = "CCSDS boundary-aware prediction-error mapper",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, errorPayload(integer), frameData,
          "canonical Unit-Delay absolute-reference/error codes whose sequential " +
            "reconstruction remains in the declared source integer domain"
        ),
        PortContract(
          "out", PortDirection.Output, mappedPayload(integer), frameData,
          "the unchanged n-bit block reference followed by CCSDS 121 section-4.4 " +
            "boundary-aware ranks in [0,2^n-1], with markers preserved and a " +
            "stalled registered result stable"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(boundaryUnmapperIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(integer)
    )
  }

  /** Contract for `CcsdsPredictionErrorUnmapper`. */
  def boundaryUnmapper(format: ScalarFormat): ModuleContract = {
    val integer = requireInteger(format)
    ModuleContract(
      identity = boundaryUnmapperIdentity,
      displayName = "CCSDS boundary-aware prediction-error unmapper",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, mappedPayload(integer), frameData,
          "one n-bit reference or CCSDS boundary-aware rank per beat; frameStart " +
            "identifies the block reference and framing is an asserted precondition"
        ),
        PortContract(
          "out", PortDirection.Output, errorPayload(integer), frameData,
          "the canonically extended reference followed by the exact signed " +
            "Unit-Delay error; the private reconstruction used to update theta " +
            "does not alter the public output domain"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(boundaryMapperIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = parameters(integer)
    )
  }

  /** Contract for `RiceRawBlockOptionCostAnalyzer`. */
  def optionCostAnalyzer(
      format: ScalarFormat,
      maxBlockSamples: Int = 64,
      maxSplitK: Int = 13,
      optionIdBits: Int = 4
  ): ModuleContract = {
    val integer = requireInteger(format)
    RiceRawBlockOptionCostWidths.requireParameters(
      integer.storageBits, maxBlockSamples, maxSplitK, optionIdBits)
    ModuleContract(
      identity = optionCostAnalyzerIdentity,
      displayName = "Exact Rice/raw framed-block option-cost analyzer",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, mappedPayload(integer), frameData,
          "one reference-plus-mapped-residual coding block with exactly one " +
            "code per beat; frameStart must mark only the uncoded reference, " +
            "frameEnd must occur by maxBlockSamples, and malformed blocks are " +
            "consumed through frameEnd before a new block is accepted"
        ),
        PortContract(
          "out", PortDirection.Output,
          optionCostResult(
            integer, maxBlockSamples, maxSplitK, optionIdBits),
          frameData,
          "one stable exact cost decision after an ascending registered " +
            "load/compare scan; smallest k wins a split tie, raw wins equality with the " +
            "best split, and selectedK is canonical zero for raw; the analyzer " +
            "retains no sample payload, so a parent must fork/store/replay the " +
            "input stream before selected-option serialization"
        ),
        PortContract(
          "error", PortDirection.Output, errorPayload, frameError,
          "unbackpressured one-cycle ProtocolViolation for invalid code counts " +
            "or framing, or CapacityExceeded when frameEnd is absent at the " +
            "configured capacity; a partial malformed block is drained"
        ),
        PortContract(
          "busy", PortDirection.Output, busyPayload, frameStatus,
          "high while a partial block, parameter scan, stable result, or " +
            "malformed-block drain is active"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> integer.canonicalName,
        "lanes" -> "1",
        "max-block-samples" -> maxBlockSamples.toString,
        "max-split-k" -> maxSplitK.toString,
        "option-id-bits" -> optionIdBits.toString
      )
    )
  }

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /** Exact source -> predictor -> mapper -> unmapper -> reconstructor graph. */
  def roundTrip(
      format: ScalarFormat
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val predictor = entry("predictor", unitDelayEncoder(format))
    val mapper = entry("mapper", boundaryMapper(format))
    val unmapper = entry("unmapper", boundaryUnmapper(format))
    val reconstructor = entry("reconstructor", unitDelayDecoder(format))
    val nodes = Vector(predictor, mapper, unmapper, reconstructor)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      nodes,
      nodes.sliding(2).map { pair =>
        ModuleInstanceEdge(
          pair.head.identity,
          "out",
          pair.last.identity,
          "in"
        )
      }.toVector
    )
  }

  /** One-way native preprocessor-to-option-analysis graph. */
  def optionAnalysisPath(
      format: ScalarFormat,
      maxBlockSamples: Int = 64,
      maxSplitK: Int = 13,
      optionIdBits: Int = 4
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val predictor = entry("predictor", unitDelayEncoder(format))
    val mapper = entry("mapper", boundaryMapper(format))
    val analyzer = entry("analyzer", optionCostAnalyzer(
      format, maxBlockSamples, maxSplitK, optionIdBits))
    ModuleInstanceGraph.build(
      optionAnalysisPathIdentity,
      Vector(predictor, mapper, analyzer),
      Vector(
        ModuleInstanceEdge(predictor.identity, "out", mapper.identity, "in"),
        ModuleInstanceEdge(mapper.identity, "out", analyzer.identity, "in")
      )
    )
  }
}
