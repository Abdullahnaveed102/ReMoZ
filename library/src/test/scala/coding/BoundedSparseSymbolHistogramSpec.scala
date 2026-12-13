/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramSpec
 *
 * - Retain distant symbols in one canonical sorted record.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies sparse sorting, counting, capacity failure, and frame recovery. */
class BoundedSparseSymbolHistogramSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedSparseSymbolHistogram"

  it should "retain distant symbols in one canonical sorted record" in {
    test(new BoundedSparseSymbolHistogram(16, 8, 3)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      def offerConfig(frameId: Int, count: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.symbolCount.poke(count.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def send(values: Seq[Int], expectCapacityError: Boolean): Unit = {
        values.zipWithIndex.foreach { case (value, index) =>
          dut.io.in.bits.symbol.poke(value.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
          dut.io.in.valid.poke(true.B)
          dut.io.in.ready.expect(true.B)
          if (expectCapacityError && index == values.size - 1) {
            dut.io.error.valid.expect(true.B)
            dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
          } else {
            dut.io.error.valid.expect(false.B)
          }
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
      }

      offerConfig(4, 6)
      send(Seq(32768, 0, 65535, 32768, 0, 32768),
        expectCapacityError = false)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.frameId.expect(4.U)
      dut.io.out.bits.symbolCount.expect(6.U)
      dut.io.out.bits.entryCount.expect(3.U)
      Seq((0, 2), (32768, 3), (65535, 1)).zipWithIndex.foreach {
        case ((symbol, frequency), index) =>
          dut.io.out.bits.entries(index).symbol.expect(symbol.U)
          dut.io.out.bits.entries(index).frequency.expect(frequency.U)
      }
      dut.clock.step(2)
      dut.io.out.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      // A fourth distinct symbol exceeds the three-entry static capacity.
      offerConfig(5, 4)
      send(Seq(30, 10, 20, 40), expectCapacityError = true)
      dut.io.out.valid.expect(false.B)

      // The rejected partial frame must not poison the next reservation.
      offerConfig(6, 2)
      send(Seq(7, 7), expectCapacityError = false)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.frameId.expect(6.U)
      dut.io.out.bits.entryCount.expect(1.U)
      dut.io.out.bits.entries(0).symbol.expect(7.U)
      dut.io.out.bits.entries(0).frequency.expect(2.U)
    }
  }
}
