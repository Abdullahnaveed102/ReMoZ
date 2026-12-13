/*
 * ReMoZ | characterization | DenseSideJoinerQualificationHarness
 *
 * - Inputs: dense (DenseSideDenseBeat), side (DenseSideValue).
 * - Output: out (DenseSideAtom).
 */

package modularhwcomp.characterization

import chisel3._
import chisel3.util._
import modularhwcomp.coding.DenseSideJoiner
import modularhwcomp.protocol._

/**
  * Registered connected-use timing harness for the public dense/side joiner.
  *
  * `DenseSideJoiner` is intentionally combinational, so a bare internal OOC
  * route has no register-to-register path and cannot produce setup/hold slack.
  * One-entry, non-flowing queues register each input and the output while
  * preserving Decoupled ordering, atomic side consumption, and backpressure.
  * Their latency and storage belong only to this characterization harness.
  */
class DenseSideJoinerQualificationHarness(
    val denseBits: Int,
    val sideBits: Int
) extends Module {
  require(denseBits >= 1)
  require(sideBits >= 1)

  val io = IO(new Bundle {
    val dense = Flipped(Decoupled(new DenseSideDenseBeat(denseBits)))
    val side = Flipped(Decoupled(new DenseSideValue(sideBits)))
    val out = Decoupled(new DenseSideAtom(denseBits, sideBits))
  })

  val denseBoundary = Module(new Queue(
    new DenseSideDenseBeat(denseBits),
    entries = 1,
    pipe = false,
    flow = false
  ))
  val sideBoundary = Module(new Queue(
    new DenseSideValue(sideBits),
    entries = 1,
    pipe = false,
    flow = false
  ))
  val outputBoundary = Module(new Queue(
    new DenseSideAtom(denseBits, sideBits),
    entries = 1,
    pipe = false,
    flow = false
  ))
  val joiner = Module(new DenseSideJoiner(denseBits, sideBits))

  denseBoundary.io.enq <> io.dense
  sideBoundary.io.enq <> io.side
  joiner.io.dense <> denseBoundary.io.deq
  joiner.io.side <> sideBoundary.io.deq
  outputBoundary.io.enq <> joiner.io.out
  io.out <> outputBoundary.io.deq
}

/** Emits the seven-bit-code/UInt16-side U280 qualification profile. */
object EmitDenseSideJoinerQualificationHarness7x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DenseSideJoinerQualificationHarness(7, 16),
    Array("--target-dir",
      "build/reusable_characterization/dense_side_joiner_harness_7x16")
  )
}
