/*
 * ReMoZ | manifest | DeltaVarIntContracts
 *
 * Native typed contracts for the exact Delta -> ZigZag -> ULEB128 demo path.
 * - Methods: uleb128FormatIdentity, deltaEncoder, deltaDecoder.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native typed contracts for the exact Delta -> ZigZag -> ULEB128 demo path. */
object DeltaVarIntContracts {
  val deltaEncoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.prediction.delta-encoder"
  )
  val deltaDecoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.prediction.delta-decoder"
  )
  val zigZagEncoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.zigzag-encoder"
  )
  val zigZagDecoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.zigzag-decoder"
  )
  val uleb128EncoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.uleb128-encoder"
  )
  val uleb128DecoderIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.coding.uleb128-decoder"
  )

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
    ordering = OrderingSemantics.InOrder
  )

  private def samplePayload(sampleBits: Int): PayloadType.Scalar =
    PayloadType.Scalar(
      ScalarFormat.SInt(sampleBits),
      envelope = ScalarEnvelope.FramedSampleBeat
    )

  private def signedCodePayload(codeBits: Int): PayloadType.Scalar =
    PayloadType.Scalar(
      ScalarFormat.SInt(codeBits),
      envelope = ScalarEnvelope.FramedCodeBeat
    )

  private def unsignedCodePayload(codeBits: Int): PayloadType.Scalar =
    PayloadType.Scalar(
      ScalarFormat.UInt(codeBits),
      envelope = ScalarEnvelope.FramedCodeBeat
    )

  /** Width-specific exact ULEB grammar, including the decoder's terminal bound. */
  def uleb128FormatIdentity(codeBits: Int): String = {
    require(codeBits >= 7, "ULEB128 codeBits must be at least seven")
    s"modularhwcomp.format.uleb128.uint-$codeBits"
  }

  def deltaEncoder(sampleBits: Int): ModuleContract = {
    require(sampleBits >= 2, "DeltaEncoder sampleBits must be at least two")
    ModuleContract(
      identity = deltaEncoderIdentity,
      displayName = "Signed first-order delta encoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, samplePayload(sampleBits), frameData,
          "one signed sample with exact frame markers"
        ),
        PortContract(
          "out", PortDirection.Output, signedCodePayload(sampleBits + 1), frameData,
          "exact signed first sample or current-minus-previous delta"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(deltaDecoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "sample-bits" -> sampleBits.toString
      )
    )
  }

  def deltaDecoder(sampleBits: Int): ModuleContract = {
    require(sampleBits >= 2, "DeltaDecoder sampleBits must be at least two")
    ModuleContract(
      identity = deltaDecoderIdentity,
      displayName = "Signed first-order delta decoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, signedCodePayload(sampleBits + 1), frameData,
          "exact signed first sample or delta code"
        ),
        PortContract(
          "out", PortDirection.Output, samplePayload(sampleBits), frameData,
          "reconstructed signed sample with exact frame markers"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(deltaEncoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "sample-bits" -> sampleBits.toString
      )
    )
  }

  def zigZagEncoder(codeBits: Int): ModuleContract = {
    require(codeBits >= 2, "ZigZag codeBits must be at least two")
    ModuleContract(
      identity = zigZagEncoderIdentity,
      displayName = "Signed-to-unsigned ZigZag mapper",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, signedCodePayload(codeBits), frameData,
          "one two's-complement signed code"
        ),
        PortContract(
          "out", PortDirection.Output, unsignedCodePayload(codeBits), frameData,
          "one equal-width unsigned ZigZag rank"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(zigZagDecoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "code-bits" -> codeBits.toString
      )
    )
  }

  def zigZagDecoder(codeBits: Int): ModuleContract = {
    require(codeBits >= 2, "ZigZag codeBits must be at least two")
    ModuleContract(
      identity = zigZagDecoderIdentity,
      displayName = "Unsigned-to-signed ZigZag inverse",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.QuantizationTransform,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, unsignedCodePayload(codeBits), frameData,
          "one unsigned ZigZag rank"
        ),
        PortContract(
          "out", PortDirection.Output, signedCodePayload(codeBits), frameData,
          "one equal-width two's-complement signed code"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(zigZagEncoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "code-bits" -> codeBits.toString
      )
    )
  }

  def uleb128Encoder(codeBits: Int): ModuleContract = {
    require(codeBits >= 7, "ULEB128 codeBits must be at least seven")
    ModuleContract(
      identity = uleb128EncoderIdentity,
      displayName = "Bounded ULEB128 encoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input, unsignedCodePayload(codeBits), frameData,
          "one unsigned code in the declared bounded width"
        ),
        PortContract(
          "out", PortDirection.Output,
          PayloadType.Bytes(1, Some(uleb128FormatIdentity(codeBits))), frameData,
          "canonical low-seven-bit-first ULEB128 bytes"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some((codeBits + 6) / 7),
      inverse = Some(uleb128DecoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "code-bits" -> codeBits.toString
      )
    )
  }

  def uleb128Decoder(codeBits: Int): ModuleContract = {
    require(codeBits >= 7, "ULEB128 codeBits must be at least seven")
    ModuleContract(
      identity = uleb128DecoderIdentity,
      displayName = "Bounded ULEB128 decoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          PayloadType.Bytes(1, Some(uleb128FormatIdentity(codeBits))), frameData,
          "bounded low-seven-bit-first ULEB128 bytes"
        ),
        PortContract(
          "out", PortDirection.Output, unsignedCodePayload(codeBits), frameData,
          "one exact unsigned code after terminal and width validation"
        ),
        PortContract(
          "error", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.stream-status"), frameError,
          "one-cycle malformed-stream pulse for framing, continuation, or width failure"
        )
      ),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(uleb128EncoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "code-bits" -> codeBits.toString
      )
    )
  }
}
