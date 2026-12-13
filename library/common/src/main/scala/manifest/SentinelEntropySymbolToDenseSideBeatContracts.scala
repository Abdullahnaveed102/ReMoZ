/*
 * ReMoZ | manifest | SentinelEntropySymbolToDenseSideBeatContracts
 *
 * Strict native contract for sentinel-derived dense/side escape annotation.
 * - Method: adapter.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.schema._

/** Strict native contract for sentinel-derived dense/side escape annotation. */
object SentinelEntropySymbolToDenseSideBeatContracts {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.generic.adapter.sentinel-entropy-symbol-to-dense-side")

  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)

  def adapter(
      symbolBits: Int,
      maxFrameSymbols: Int,
      sideSentinel: BigInt
  ): ModuleContract = {
    require(symbolBits >= 1)
    require(maxFrameSymbols >= 1)
    require(sideSentinel >= 0 && sideSentinel < (BigInt(1) << symbolBits))
    ModuleContract(
      identity = identity,
      displayName = "Sentinel entropy-symbol to dense/side adapter",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.FrameTransform,
      ports = Vector(
        PortContract(
          "in", PortDirection.Input,
          MsbHuffmanContracts.entropySymbolFrame(
            symbolBits, maxFrameSymbols),
          frameData,
          "one exact framed entropy symbol"),
        PortContract(
          "out", PortDirection.Output,
          DenseSideContracts.densePayload(symbolBits),
          frameData,
          "the unchanged symbol and markers with needsSide true exactly for " +
            "the elaboration-time sentinel")),
      stateScope = StateScope.Beat,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "max-frame-symbols" -> maxFrameSymbols.toString,
        "side-sentinel" -> sideSentinel.toString,
        "symbol-bits" -> symbolBits.toString))
  }
}
