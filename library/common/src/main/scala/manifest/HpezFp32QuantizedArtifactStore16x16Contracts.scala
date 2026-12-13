/*
 * ReMoZ | manifest | HpezFp32QuantizedArtifactStore16x16Contracts
 *
 * Strict public and implementation contracts for retained HPEZ Q2 artifacts.
 * - Method: implementation.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict public and implementation contracts for retained HPEZ Q2 artifacts. */
object HpezFp32QuantizedArtifactStore16x16Contracts {
  val adapterIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.family.hpez.fp32-encoded-sample-to-dense-side-atom-16x16")
  val serviceIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.pipeline.hpez.fp32-q2-quantized-artifact-store-16x16")

  private val addressedFrame = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.ExplicitAddress)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val error = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.Unordered)
  private val busy = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  val adapter: ModuleContract = ModuleContract(
    identity = adapterIdentity,
    displayName = "HPEZ FP32 quantized record to canonical dense/side atom",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.InterfaceAdapter,
    interfaceProfile = InterfaceProfile.FrameTransform,
    ports = Vector(
      PortContract(
        "in", PortDirection.Input,
        HpezFp32PredictiveFrontEnd16x16Contracts.resultPayload,
        addressedFrame,
        "one successful address-qualified record; ordinal, anchor, level, " +
          "escape, marker, and canonical unused-side fields are validated"),
      PortContract(
        "out", PortDirection.Output,
        DenseSideContracts.atomPayload(16, 32),
        frameData,
        "UInt16 quantization index plus an ordered raw FP32 side word exactly " +
          "when index zero denotes an unpredictable value"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"),
        error,
        "same-transfer ProtocolViolation for a malformed family record; no " +
          "partial canonical atom is exposed")),
    stateScope = StateScope.Stateless,
    stallBehavior = StallBehavior.FullyStallable,
    correctness = CorrectnessClass.Structural,
    maxOutputPerInput = Some(1),
    inverse = None,
    reuseScope = ReuseScope.FormatBoundary("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "dense-bits" -> "16",
      "escape-index" -> "0",
      "extent" -> "16x16",
      "side-bits" -> "32"))

  private val front =
    HpezFp32PredictiveFrontEnd16x16Contracts.service
  private val store = DenseSideFrameStorageContracts.frameStoreAddressed(
    denseBits = 16,
    sideBits = 32,
    maxDenseItems = 256,
    maxSideItems = 256,
    frameIdBits = 16,
    metadataBits = 256,
    sideSentinel = Some(0),
    useExplicitBlockRam = true)
  private def storeInput(name: String): PortContract =
    store.inputs.find(_.name == name).get
  private def storeOutput(name: String): PortContract =
    store.outputs.find(_.name == name).get

  val service: ModuleContract = ModuleContract(
    identity = serviceIdentity,
    displayName = "HPEZ Q2 FP32 predictive artifact store",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.StorageBuffering,
    interfaceProfile = InterfaceProfile.AddressedStore,
    ports = Vector(
      front.inputs.find(_.name == "config").get,
      front.inputs.find(_.name == "in").get,
      storeOutput("descriptor"),
      storeInput("dense_read"),
      storeOutput("dense_out"),
      storeInput("side_read"),
      storeOutput("side_out"),
      storeInput("release"),
      PortContract(
        "error", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.stream-status"),
        error,
        "one-shot configuration, prediction, canonical-adaptation, capture, " +
          "addressed-read, or release fault; the complete child graph resets"),
      PortContract(
        "busy", PortDirection.Output,
        PayloadType.Record("modularhwcomp.record.busy-flag"),
        busy,
        "high from source configuration until exact-frame-id artifact release")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = front.correctness,
    maxOutputPerInput = None,
    inverse = None,
    reuseScope = ReuseScope.FamilyCore("hpez"),
    elaborationParameters = ElaborationParameterBinding.canonical(
      "algorithm" -> "qoz-2.0.0.0-q2-interpolation-quantization",
      "dense-artifact" -> "256-uint16-indices",
      "extent" -> "16x16",
      "metadata" -> "four-binary64-level-bounds-lane0-lsb",
      "side-artifact" -> "ordered-index-zero-fp32-words",
      "storage" -> "explicit-block-ram"),
    numericOperationPolicy = front.numericOperationPolicy.map(policy =>
      policy.copy(rejectEnforcement = Some(RejectEnforcement(
        statusOutput = Some("error"))))))
}

/** Direct physical data edges inside the retained HPEZ artifact service. */
object HpezFp32QuantizedArtifactStore16x16InstanceGraphs {
  val implementationIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.hpez.fp32-q2-quantized-artifact-store-16x16")

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def implementation:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val front = entry(
      "predictive-front-end",
      HpezFp32PredictiveFrontEnd16x16Contracts.service)
    val adapter = entry(
      "family-adapter",
      HpezFp32QuantizedArtifactStore16x16Contracts.adapter)
    val splitter = entry(
      "dense-side-splitter",
      DenseSideContracts.splitter(16, 32))
    val store = entry(
      "addressed-store",
      DenseSideFrameStorageContracts.frameStoreAddressed(
        denseBits = 16,
        sideBits = 32,
        maxDenseItems = 256,
        maxSideItems = 256,
        frameIdBits = 16,
        metadataBits = 256,
        sideSentinel = Some(0),
        useExplicitBlockRam = true))

    ModuleInstanceGraph.build(
      implementationIdentity,
      Vector(front, adapter, splitter, store),
      Vector(
        ModuleInstanceEdge(front.identity, "out", adapter.identity, "in"),
        ModuleInstanceEdge(adapter.identity, "out", splitter.identity, "in"),
        ModuleInstanceEdge(
          splitter.identity, "dense", store.identity, "dense_in"),
        ModuleInstanceEdge(
          splitter.identity, "side", store.identity, "side_in")))
  }
}
