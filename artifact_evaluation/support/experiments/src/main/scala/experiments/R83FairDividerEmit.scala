/*
 * ReMoZ | experiments | R83FairDividerEmit
 *
 * Isolated RTL artifacts for the fair shared-divider comparison.
 * - RTL emitter: EmitR83FairDividerProfiles.
 */

package modularhwcomp.experiments

import chisel3.stage.ChiselStage
import modularhwcomp.pipelines.quantizedsparsemap.QuantizedSparseMapSimpleIntCompressor
import modularhwcomp.pipelines.szx.SzxSimpleIntCompressor

/** Isolated RTL artifacts for the fair shared-divider comparison. */
object EmitR83FairDividerProfiles extends App {
  for (early <- Seq(false, true); qpc <- Seq(1, 3)) {
    val architecture = s"qpc$qpc-${if (early) "early" else "fixed"}"
    (new ChiselStage).emitVerilog(
      new SzxSimpleIntCompressor(16, 64, 4,
        dividerQuotientBitsPerCycle = qpc, dividerEnableEarlyExit = early),
      Array("--target-dir", s"build/r83_fair_divider/zxi1_$architecture"))
    (new ChiselStage).emitVerilog(
      new QuantizedSparseMapSimpleIntCompressor(16, 64, 4, 8,
        dividerQuotientBitsPerCycle = qpc, dividerEnableEarlyExit = early),
      Array("--target-dir", s"build/r83_fair_divider/qsm_$architecture"))
  }
}
