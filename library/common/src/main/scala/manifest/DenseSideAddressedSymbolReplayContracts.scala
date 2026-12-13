/*
 * ReMoZ | manifest | DenseSideAddressedSymbolReplayContracts
 *
 * Strict contract for addressed dense-lane replay into entropy symbols.
 * - Methods: replay, instances, checkedStoreReplay.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict contract for addressed dense-lane replay into entropy symbols. */
object DenseSideAddressedSymbolReplayContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.interface.dense-side-addressed-symbol-replay")

  private val frameMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val request = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.ExplicitAddress)
  private val response = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Addressed, OrderingSemantics.InOrder)
  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val framePulse = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameStatus = PortSemantics(
    PortRole.Status, TransferProtocol.Combinational,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  private def input(contract: ModuleContract, name: String): PayloadType =
    contract.inputs.find(_.name == name).getOrElse(
      throw new IllegalStateException(
        s"${contract.identity} has no input named $name")).payload

  private def output(contract: ModuleContract, name: String): PayloadType =
    contract.outputs.find(_.name == name).getOrElse(
      throw new IllegalStateException(
        s"${contract.identity} has no output named $name")).payload

  def replay(
      symbolBits: Int,
      sideBits: Int,
      maxFrameItems: Int,
      maxSideItems: Int,
      frameIdBits: Int = 16,
      metadataBits: Int = 1,
      sideSentinel: Option[BigInt] = None): ModuleContract = {
    val store = DenseSideFrameStorageContracts.frameStoreAddressed(
      denseBits = symbolBits,
      sideBits = sideBits,
      maxDenseItems = maxFrameItems,
      maxSideItems = maxSideItems,
      frameIdBits = frameIdBits,
      metadataBits = metadataBits,
      sideSentinel = sideSentinel)
    val sentinelText = sideSentinel.map(_.toString).getOrElse("none")

    ModuleContract(
      identity = identity,
      displayName = "Dense/side addressed entropy-symbol replay",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "descriptor", PortDirection.Input, output(store, "descriptor"),
          frameMetadata,
          "one retained-frame owner descriptor; nonzero dense count, bounded " +
            "side count, and sideCount <= denseCount are checked"),
        PortContract(
          "dense_in", PortDirection.Input, output(store, "dense_out"),
          response,
          "one response for the outstanding sequential address; markers, total " +
            "needsSide cardinality, and optional sentinel equivalence are checked"),
        PortContract(
          "dense_read", PortDirection.Output, input(store, "dense_read"),
          request,
          "stable sequential address with at most one outstanding request"),
        PortContract(
          "out", PortDirection.Output,
          MsbHuffmanContracts.entropySymbolFrame(
            symbolBits, maxFrameItems),
          frameData,
          "the dense word is preserved exactly as one entropy symbol; previous " +
            "accepted outputs are not rolled back by a later malformed response"),
        PortContract(
          "error", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.stream-status"), framePulse,
          "registered UnsupportedConfig or ProtocolViolation pulse; no malformed " +
            "response is exposed"),
        PortContract(
          "busy", PortDirection.Output,
          PayloadType.Record("modularhwcomp.record.busy-flag"), frameStatus,
          "high from descriptor acceptance through final-symbol acceptance")),
      stateScope = StateScope.Frame,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "frame-id-bits" -> frameIdBits.toString,
        "max-frame-items" -> maxFrameItems.toString,
        "max-side-items" -> maxSideItems.toString,
        "metadata-bits" -> metadataBits.toString,
        "side-sentinel" -> sentinelText,
        "side-bits" -> sideBits.toString,
        "symbol-bits" -> symbolBits.toString))
  }
}

/** Direct native graph from an addressed dense/side store into symbol replay. */
object DenseSideAddressedSymbolReplayInstanceGraphs {
  final case class StoreReplayInstances(
      store: ModuleInstanceEntry,
      replay: ModuleInstanceEntry
  ) {
    val entries: Vector[ModuleInstanceEntry] = Vector(store, replay)
  }

  val checkedStoreReplayIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.graph.dense-side-addressed-symbol-replay")

  private def entry(
      key: String,
      contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def instances(
      symbolBits: Int,
      sideBits: Int,
      maxFrameItems: Int,
      maxSideItems: Int,
      frameIdBits: Int = 16,
      metadataBits: Int = 1,
      sideSentinel: Option[BigInt] = None,
      useExplicitBlockRam: Boolean = false
  ): StoreReplayInstances = StoreReplayInstances(
    entry(
      "addressed-store",
      DenseSideFrameStorageContracts.frameStoreAddressed(
        symbolBits, sideBits, maxFrameItems, maxSideItems, frameIdBits,
        metadataBits, sideSentinel,
        useExplicitBlockRam = useExplicitBlockRam)),
    entry(
      "symbol-replay",
      DenseSideAddressedSymbolReplayContracts.replay(
        symbolBits, sideBits, maxFrameItems, maxSideItems, frameIdBits,
        metadataBits, sideSentinel)))

  def checkedStoreReplay(
      symbolBits: Int,
      sideBits: Int,
      maxFrameItems: Int,
      maxSideItems: Int,
      frameIdBits: Int = 16,
      metadataBits: Int = 1,
      sideSentinel: Option[BigInt] = None,
      useExplicitBlockRam: Boolean = false
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val storeReplay = instances(
      symbolBits, sideBits, maxFrameItems, maxSideItems, frameIdBits,
      metadataBits, sideSentinel, useExplicitBlockRam)
    ModuleInstanceGraph.build(
      checkedStoreReplayIdentity,
      storeReplay.entries,
      Vector(
        ModuleInstanceEdge(
          storeReplay.store.identity, "descriptor",
          storeReplay.replay.identity, "descriptor"),
        ModuleInstanceEdge(
          storeReplay.replay.identity, "dense_read",
          storeReplay.store.identity, "dense_read"),
        ModuleInstanceEdge(
          storeReplay.store.identity, "dense_out",
          storeReplay.replay.identity, "dense_in")))
  }
}
