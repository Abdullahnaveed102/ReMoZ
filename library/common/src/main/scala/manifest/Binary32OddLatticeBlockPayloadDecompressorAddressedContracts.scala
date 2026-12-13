/*
 * ReMoZ | manifest | Binary32OddLatticeBlockPayloadDecompressorAddressedContracts
 *
 * Native schema-1.7 contract for the connected strict BOL1 block inverse.
 * - Methods: command, decision, decompressor.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.schema._

/** Native schema-1.7 contract for the connected strict BOL1 block inverse. */
object Binary32OddLatticeBlockPayloadDecompressorAddressedContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.binary32-odd-lattice-bol1-block-payload-decompressor-addressed"
  )

  private val errorPayload =
    PayloadType.Record("modularhwcomp.record.stream-status")
  private val busyPayload =
    PayloadType.Record("modularhwcomp.record.busy-flag")

  private val blockMetadata = PortSemantics(
    PortRole.Metadata,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockBytes = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val blockDecision = PortSemantics(
    PortRole.Status,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val frameData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Frame,
    OrderingSemantics.InOrder
  )
  private val blockError = PortSemantics(
    PortRole.Status,
    TransferProtocol.ValidPulse,
    BoundarySemantics.Block,
    OrderingSemantics.Unordered
  )
  private val blockStatus = PortSemantics(
    PortRole.Status,
    TransferProtocol.Combinational,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  private def checkedCapacity(maxBlockSize: Int): Int = {
    require(
      maxBlockSize >= 1 && maxBlockSize <= 64,
      "BOL1 addressed block decompressor capacity must be in [1, 64]"
    )
    maxBlockSize
  }

  def command(maxBlockSize: Int): PayloadType.Record =
    Binary32OddLatticeBlockPayloadParserAddressedContracts.command(
      checkedCapacity(maxBlockSize))

  val bytes: PayloadType.Bytes =
    Binary32OddLatticeFrameHeaderContracts.bytes

  def decision(maxBlockSize: Int): PayloadType.Record =
    Binary32OddLatticeBlockReconstructorAddressedContracts.decision(
      checkedCapacity(maxBlockSize))

  val reconstructed: PayloadType.Scalar =
    Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructed

  def decompressor(maxBlockSize: Int = 64): ModuleContract = {
    checkedCapacity(maxBlockSize)
    ModuleContract(
      identity = identity,
      displayName = "Strict addressed binary32 odd-lattice BOL1 block payload decompressor",
      schema = ContractSchema.moduleContract17,
      contractRevision = SchemaRevision(1, 1),
      category = ModuleCategory.FormatEncapsulation,
      interfaceProfile = InterfaceProfile.FormatBoundary,
      ports = Vector(
        PortContract(
          "command",
          PortDirection.Input,
          command(maxBlockSize),
          blockMetadata,
          "one authoritative full BlockTag and the frame's positive finite nonzero " +
            "binary32 error-bound bits for one independently delimited BOL1 block; " +
            "itemCount must be in [1,maxBlockSize], and the parent must derive the " +
            "tag from a previously validated frame header before offering any byte"
        ),
        PortContract(
          "in",
          PortDirection.Input,
          bytes,
          blockBytes,
          "the exact uninterrupted bytes of one scalar BOL1 block payload with " +
            "nBytes=1 and frameStart=false; raw/numeric/mixed grammar, canonical " +
            "padding, widths, counts, candidate cost, and the last-block frameEnd " +
            "marker are checked by the strict parser; bytes have no block-local " +
            "resynchronization marker, so any parse error requires the parent to " +
            "abort and discard the complete surrounding frame"
        ),
        PortContract(
          "decision",
          PortDirection.Output,
          decision(maxBlockSize),
          blockDecision,
          "exactly one stable tagged reconstruction result per accepted command; " +
            "Success and reconstructedAvailable are published only after the " +
            "complete payload has been parsed into a private artifact, every " +
            "addressed replay response and aggregate count/width audit succeeds, " +
            "and raw retention or checked candidate reconstruction completes; an " +
            "unavailable decision exposes no sample; child responses and descriptors " +
            "cross registered validation phases before state or ownership changes"
        ),
        PortContract(
          "reconstructed",
          PortDirection.Output,
          reconstructed,
          frameData,
          "only after an accepted successful decision, exactly command.tag.itemCount " +
            "one-sample binary32 stored-pattern beats replay in source order with " +
            "frame markers rederived from the full tag; raw and bypass words copy " +
            "exactly, numeric codes use checked odd-lattice reconstruction and RNE, " +
            "and malformed or inconsistent bytes can never expose a partial block"
        ),
        PortContract(
          "error",
          PortDirection.Output,
          errorPayload,
          blockError,
          "deterministic-priority one-shot diagnostic from strict parsing or checked " +
            "reconstruction; the backpressured decision is the durable block result, " +
            "and after a byte-grammar failure the parent must abort the whole BOL1 " +
            "frame rather than issuing another block command in that frame"
        ),
        PortContract(
          "busy",
          PortDirection.Output,
          busyPayload,
          blockStatus,
          "high while either the parser or reconstructor retains command, bytes, " +
            "private artifact ownership, addressed work, a backpressured decision " +
            "or sample, or the internal exact-tag release handshake"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(maxBlockSize),
      inverse = None,
      reuseScope = ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "format" -> ScalarFormat.binary32.canonicalName,
        "input-bytes-per-beat" -> "1",
        "internal-parser" ->
          Binary32OddLatticeBlockPayloadParserAddressedContracts.identity.value,
        "internal-reconstructor" ->
          Binary32OddLatticeBlockReconstructorAddressedContracts.identity.value,
        "max-block-size" -> maxBlockSize.toString,
        "parent-responsibility" -> "validated-header-tag-routing-and-whole-frame-abort",
        "registered-child-phases" ->
          "parser-response-audits-and-reconstructor-descriptor-validation",
        "service-scope" -> "one-bol1-block-not-complete-frame-codec"
      ),
      numericOperationPolicy = None
    )
  }
}
