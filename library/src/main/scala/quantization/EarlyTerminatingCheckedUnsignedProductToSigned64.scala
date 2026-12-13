/*
 * ReMoZ | quantization | EarlyTerminatingCheckedUnsignedProductToSigned64
 *
 * Exact checked `base + code * step` service with data-dependent latency.
 * - RTL emitter: EmitEarlyTerminatingCheckedUnsignedProductToSigned64.
 */

package modularhwcomp.quantization

/**
  * Exact checked `base + code * step` service with data-dependent latency.
  *
  * This concrete reusable variant shares the baseline request/result records
  * and arithmetic checks.  It performs one shift/add iteration for code zero
  * and otherwise stops immediately after the highest set code bit has been
  * processed.  The registered final-validation phase, canonical failure value,
  * ready/valid reservation, backpressure stability, and no-turnover retirement
  * behavior are identical to the fixed-64 baseline.
  *
  * Keeping a separate concrete identity makes latency policy an explicit
  * library choice and preserves the original service as an A/B reference.
  */
class EarlyTerminatingCheckedUnsignedProductToSigned64
    extends IterativeCheckedUnsignedProductToSigned64(
      terminateWhenCodeExhausted = true
    )

object EmitEarlyTerminatingCheckedUnsignedProductToSigned64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new EarlyTerminatingCheckedUnsignedProductToSigned64,
    Array(
      "--target-dir",
      "build/early_terminating_checked_unsigned_product_to_signed64"
    )
  )
}
