/*
 * ReMoZ | adapters | SentinelEntropySymbolToDenseSideBeat
 *
 * - Input: in (EntropySymbolBeat).
 * - Output: out (DenseSideDenseBeat).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{DenseSideDenseBeat, EntropySymbolBeat}

/**
  * Marks one distinguished entropy symbol as a dense/side escape.
  *
  * This one-beat elastic adapter preserves every symbol and both frame markers
  * while deriving needsSide from an elaboration-time sentinel. Registering the
  * result makes the public boundary stall-stable and prevents a combinational
  * payload path between an entropy decoder and DenseSideJoiner.
  */
class SentinelEntropySymbolToDenseSideBeat(
    val symbolBits: Int,
    val sideSentinel: BigInt
) extends Module {
  require(symbolBits >= 1)
  require(sideSentinel >= 0 && sideSentinel < (BigInt(1) << symbolBits))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new DenseSideDenseBeat(symbolBits))
  })

  val full = RegInit(false.B)
  val stored = Reg(new DenseSideDenseBeat(symbolBits))

  io.in.ready := !full || io.out.ready
  io.out.valid := full
  io.out.bits := stored

  when(io.in.ready) {
    full := io.in.valid
    when(io.in.valid) {
      stored.data := io.in.bits.symbol
      stored.needsSide := io.in.bits.symbol === sideSentinel.U
      stored.frameStart := io.in.bits.frameStart
      stored.frameEnd := io.in.bits.frameEnd
    }
  }
}

object EmitSentinelEntropySymbolToDenseSideBeatUInt16Zero extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SentinelEntropySymbolToDenseSideBeat(
      symbolBits = 16, sideSentinel = 0),
    Array(
      "--target-dir",
      "build/sentinel_entropy_symbol_to_dense_side_u16_zero"))
}
