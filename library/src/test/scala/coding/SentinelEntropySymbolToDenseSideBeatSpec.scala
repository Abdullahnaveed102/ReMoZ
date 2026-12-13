/*
 * ReMoZ | coding | SentinelEntropySymbolToDenseSideBeatSpec
 *
 * - Preserve symbols and markers while deriving side demand.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Transfer and marker checks for the generic sentinel escape adapter. */
class SentinelEntropySymbolToDenseSideBeatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SentinelEntropySymbolToDenseSideBeat"

  it should "preserve symbols and markers while deriving side demand" in {
    test(new SentinelEntropySymbolToDenseSideBeat(16, sideSentinel = 0)) {
      dut =>
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.clock.step()

        val values = Vector(0, 7, 65535, 0)
        values.zipWithIndex.foreach { case (value, index) =>
          dut.io.in.bits.symbol.poke(value.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
          dut.io.in.valid.poke(true.B)
          dut.io.out.ready.poke(false.B)
          dut.io.in.ready.expect(true.B)
          dut.clock.step()

          dut.io.in.valid.poke(false.B)
          dut.io.in.ready.expect(false.B)
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.data.expect(value.U)
          dut.io.out.bits.needsSide.expect((value == 0).B)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == values.size - 1).B)
          dut.clock.step(2)
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.data.expect(value.U)

          dut.io.out.ready.poke(true.B)
          dut.io.in.ready.expect(true.B)
          dut.clock.step()
          dut.io.out.ready.poke(false.B)
          dut.io.out.valid.expect(false.B)
        }
        dut.io.in.valid.poke(false.B)
    }
  }
}
