/*
 * ReMoZ | manifest | Binary32OddLatticeFrameCompressorContracts
 *
 * Native schema-1.7 contracts for the complete scalar-byte BOL1 forward path.
 * - Methods: config, input, compressor.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contracts for the complete scalar-byte BOL1 forward path. */
object Binary32OddLatticeFrameCompressorContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.binary32-odd-lattice-bol1-frame-compressor"
  )
  val controllerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-frame-compressor-controller"
  )

  val configSchema: String =
    "modularhwcomp.record.binary32-odd-lattice-bol1-frame-compression-config"

  val result: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.frame-result",
    Vector(RecordParameterBinding("output-ports", "1"))
  )

  private val streamStatus =
    PayloadType.Record("modularhwcomp.record.stream-status")

  private val frameConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameResult = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val frameStatus = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val blockConfiguration = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 64,
      "BOL1 frame compressor block capacity must be in [1, 64]"
    )
    maxBlockSize
  }

  private def checkedModuleId(moduleId: Int): Int = {
    require(
      moduleId >= 0 && moduleId < (1 << 16),
      "BOL1 frame compressor moduleId must fit UInt16"
    )
    moduleId
  }

  private def blockSizeBits(maxBlockSize: Int): Int = {
    checkedCapacity(maxBlockSize)
    32 - Integer.numberOfLeadingZeros(maxBlockSize)
  }

  /** Exact physical compression command specialization accepted by the RTL. */
  def config(maxBlockSize: Int = 64): PayloadType.Record = {
    checkedCapacity(maxBlockSize)
    PayloadType.Record(
      configSchema,
      Vector(
        RecordParameterBinding("block-capacity", maxBlockSize.toString),
        RecordParameterBinding(
          "block-size-bits",
          blockSizeBits(maxBlockSize).toString
        ),
        RecordParameterBinding(
          "block-size-domain",
          s"one-through-$maxBlockSize"
        ),
        RecordParameterBinding("contract-version", "current"),
        RecordParameterBinding("element-bits", "32"),
        RecordParameterBinding(
          "error-bound-domain",
          "positive-finite-nonzero-binary32-stored-pattern"
        ),
        RecordParameterBinding(
          "field-00",
          "frame-command-known-equal-input-and-source-counts"
        ),
        RecordParameterBinding(
          "field-01",
          s"block-size-uint${blockSizeBits(maxBlockSize)}"
        ),
        RecordParameterBinding(
          "field-02",
          "error-bound-binary32-stored-bits"
        ),
        RecordParameterBinding("flags", "0"),
        RecordParameterBinding("signed-data", "false"),
        RecordParameterBinding(
          "source-count-domain",
          "known-zero-through-block-size-times-two-to-32-minus-one-block"
        )
      ).sortBy(_.name)
    )
  }

  val bytes: PayloadType.Bytes =
    Binary32OddLatticeFrameHeaderContracts.bytes

  def input(maxBlockSize: Int = 64): PayloadType.Scalar =
    Binary32OddLatticeBlockCompressorAddressedContracts.input(
      checkedCapacity(maxBlockSize)
    )

  private def parameters(
      maxBlockSize: Int,
      moduleId: Int
  ): Vector[ElaborationParameterBinding] =
    ElaborationParameterBinding.canonical(
      "format" -> ScalarFormat.binary32.canonicalName,
      "header-bytes" -> Binary32OddLatticeFrameHeaderContracts.headerBytes.toString,
      "input-lanes" -> "1",
      "input-nsamples" -> "exactly-one",
      "internal-block-compressor" ->
        Binary32OddLatticeBlockCompressorAddressedContracts.identity.value,
      "internal-header-serializer" ->
        Binary32OddLatticeFrameHeaderContracts.serializerIdentity.value,
      "max-block-size" -> checkedCapacity(maxBlockSize).toString,
      "module-id" -> checkedModuleId(moduleId).toString,
      "output-bytes-per-beat" -> "1",
      "serialized-block-scheduling" -> "one-block-at-a-time",
      "scheduler-retiming" ->
        "registered-input-countdown-block-tag-and-block-completion",
      "truncation-policy" ->
        "parent-must-deliver-known-source-count-no-local-timeout"
    )

  /** Complete external binary32-sample to scalar-byte BOL1 boundary. */
  def compressor(
      maxBlockSize: Int = 64,
      moduleId: Int = 740
  ): ModuleContract = {
    checkedCapacity(maxBlockSize)
    checkedModuleId(moduleId)
    ModuleContract(
      identity = identity,
      displayName = "Complete binary32 odd-lattice BOL1 frame compressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "cfg",
          PortDirection.Input,
          config(maxBlockSize),
          frameConfiguration,
          "one independently accepted compression command: contractVersion " +
            "must be current, both inputCountKnown and sourceCountKnown must be " +
            "true with equal UInt64 inputItemCount and sourceItemCount, " +
            "elementBits must be 32, signedData false, flags zero, blockSize in " +
            "[1,maxBlockSize], sourceItemCount no greater than " +
            "blockSize*(2^32-1), " +
            "and errorBoundBits a positive finite nonzero binary32 stored " +
            "pattern; an unsupported command accepts no sample, emits no byte, " +
            "and terminates with UnsupportedConfig"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          input(maxBlockSize),
          frameData,
          "exactly the declared sourceItemCount binary32 stored-pattern samples, " +
            "one active lane per beat with nSamples equal to one, frameStart true " +
            "only on the first declared sample, and frameEnd true only on the " +
            "last; an accepted malformed beat is the terminal observation and " +
            "only its active nSamples contributes to result.inputItems; capture " +
            "is count-driven and this boundary has no timeout or abort input, so " +
            "a producer that stops before the declared count stalls the frame " +
            "until enclosing reset rather than producing a truncation result"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          bytes,
          frameData,
          "one exact canonical scalar-byte BOL1 record per successful frame: the " +
            "fixed 20-byte header precedes independently selected raw, numeric, " +
            "or mixed block records, nBytes equals one, frameStart is asserted " +
            "only on physical byte zero, and frameEnd only on header byte 19 for " +
            "an empty frame or the final byte of the selected final block; byte " +
            "serialization is exact, while finite numeric sample reconstruction " +
            "is bounded-lossy under cfg.errorBoundBits and raw or nonfinite bypass " +
            "stored patterns are exact; a later failure may follow transferred " +
            "header, prior-block, or current-block prefix bytes, no synthetic " +
            "frameEnd is emitted, and the consumer must discard the entire " +
            "failed frame according to the terminal result"
        ),
        PortContract(
          "result",
          PortDirection.Output,
          result,
          frameResult,
          "exactly one stable backpressured FrameResult per accepted command: " +
            "frameId echoes cfg.frame.frameId, sourceId is moduleId, inputItems " +
            "counts accepted active source samples, outputItems(0) and " +
            "outputBytes(0) both equal the number of transferred compressed " +
            "bytes, and blockCount counts successfully committed blocks; " +
            "Success is authoritative only after the declared source count and " +
            "canonical final marker agree and the final block owners are released, " +
            "while every child, envelope, or protocol failure resets both children " +
            "before the next command is accepted and requires failed-frame discard"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.AbsoluteErrorBound(
        "cfg.error_bound_bits for every successfully encoded finite numeric position; raw and nonfinite bypass positions preserve exact stored bits"
      ),
      maxOutputPerInput = None,
      inverse = Some(Binary32OddLatticeFrameDecompressorContracts.identity),
      reuseScope = ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"),
      elaborationParameters = parameters(maxBlockSize, moduleId),
      numericOperationPolicy = None
    )
  }

  /**
    * Parent-local routing and lifecycle logic made explicit for a truthful
    * connected graph. Exact here describes record routing, validation, and
    * accounting; the complete public codec remains bounded-lossy.
    */
  def controller(
      maxBlockSize: Int = 64,
      moduleId: Int = 740
  ): ModuleContract = {
    checkedCapacity(maxBlockSize)
    checkedModuleId(moduleId)
    ModuleContract(
      identity = controllerIdentity,
      displayName = "BOL1 frame compressor routing and lifecycle controller",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 2),
      category = ModuleCategory.ProtocolController,
      interfaceProfile = InterfaceProfile.ProtocolControl,
      ports = Vector(
        PortContract("cfg", PortDirection.Input, config(maxBlockSize),
          frameConfiguration,
          "public compression command validated and retained through one terminal result"),
        PortContract("frame_in", PortDirection.Input, input(maxBlockSize), frameData,
          "public source samples count-checked, marker-checked, and routed serially to blocks"),
        PortContract("frame_out", PortDirection.Output, bytes, frameData,
          "exact parent-selected header or block bytes with whole-frame markers rechecked"),
        PortContract("result", PortDirection.Output, result, frameResult,
          "authoritative exact frame accounting and lifecycle result held under backpressure"),
        PortContract(
          "header_command",
          PortDirection.Output,
          Binary32OddLatticeFrameHeaderContracts.header(maxBlockSize),
          frameData,
          "one exact typed BOL1 header command derived from the validated public command"
        ),
        PortContract("header_out", PortDirection.Input, bytes, frameData,
          "the exact 20-byte header stream selected before any block byte"),
        PortContract("header_error", PortDirection.Input, streamStatus, frameStatus,
          "the serializer diagnostic consumed as a terminal child failure"),
        PortContract(
          "block_command",
          PortDirection.Output,
          Binary32OddLatticeBlockCompressorAddressedContracts.command(maxBlockSize),
          blockConfiguration,
          "one full BlockTag derived from frameId, block index, configured block " +
            "size and registered remaining source count, captured before valid " +
            "and paired with the retained error bound"
        ),
        PortContract("block_in", PortDirection.Output, input(maxBlockSize), frameData,
          "one canonical source sample at a time routed to the active serial block"),
        PortContract("block_out", PortDirection.Input, bytes, blockData,
          "canonical selected block bytes whose local and final-frame markers are rechecked"),
        PortContract(
          "block_completion",
          PortDirection.Input,
          Binary32OddLatticeBlockCompressorAddressedContracts.completion,
          blockMetadata,
          "the sole durable block authority: full tags, byte count, serialization " +
            "state, status, and owner-release flags are first captured; completion " +
            "validity proves every advertised live owner has released, " +
            "rawOwnerReleased is checked because raw ownership is mandatory, and " +
            "candidateOwnerReleased may canonically be false when the child " +
            "advertised no candidate artifact"
        )
      ),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = None,
      inverse = None,
      reuseScope = ReuseScope.PipelineRecipe("binary32proof"),
      elaborationParameters = (parameters(maxBlockSize, moduleId) ++
        ElaborationParameterBinding.canonical(
          "controller-correctness-scope" ->
            "exact-record-routing-validation-and-accounting-not-lossless-source-transform",
          "controller-responsibility" ->
            "config-validation-header-block-mux-tag-derivation-marker-count-validation-result-join-child-reset",
          "parent-local-routing-omissions" ->
            "config-to-header-and-block-field-construction-header-block-output-mux",
          "unconsumed-child-observations" ->
            "header-done-block-error-block-busy"
        )).sortBy(_.name),
      numericOperationPolicy = None
    )
  }
}
