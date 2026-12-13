/*
 * ReMoZ | manifest | SentinelEntropySymbolToDenseSideBeatNativeContractsSpec
 *
 * - Connect the HPEZ entropy output directly to the generic joiner.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Native type and category regression for the sentinel escape adapter. */
class SentinelEntropySymbolToDenseSideBeatNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "sentinel entropy-symbol dense/side native contract"

  it should "connect the HPEZ entropy output directly to the generic joiner" in {
    val decoder =
      HpezFp32EntropyByteScheduler16x16Contracts.decoder
    val adapter = SentinelEntropySymbolToDenseSideBeatContracts.adapter(
      symbolBits = 16, maxFrameSymbols = 256, sideSentinel = 0)
    val joiner = DenseSideContracts.joiner(16, 32)
    val decoderOut = decoder.outputs.find(_.name == "out").get
    val adapterIn = adapter.inputs.find(_.name == "in").get
    val adapterOut = adapter.outputs.find(_.name == "out").get
    val joinerDense = joiner.inputs.find(_.name == "dense").get

    assert(decoderOut.payload == adapterIn.payload)
    assert(adapterOut.payload == joinerDense.payload)
    assert(decoderOut.semantics == adapterIn.semantics)
    assert(adapterOut.semantics == joinerDense.semantics)
    assert(adapter.category == ModuleCategory.InterfaceAdapter)
    assert(adapter.stateScope == StateScope.Beat)
    assert(adapter.stallBehavior == StallBehavior.FullyStallable)
    assert(adapter.reuseScope == ReuseScope.GenericPrimitive)
    assert(CategoryContractPolicy.validate(adapter).isEmpty)
  }
}
