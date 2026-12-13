/*
 * ReMoZ | coding | SparseHistogramArchitectureBoundarySpec
 *
 * - Let a full iterative table count repeats and recover during its delayed error pulse.
 * - Make one-hot commit exactly equivalent and keep II two at full capacity.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Architecture-boundary tests shared conceptually by the iterative and
  * two-phase sparse-histogram implementations.
  */
class SparseHistogramArchitectureBoundarySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "sparse-histogram architecture boundaries"

  private def expected(values: Seq[Int]): Seq[(Int, Int)] =
    values.groupBy(identity).toSeq
      .map { case (symbol, occurrences) => symbol -> occurrences.size }
      .sortBy(_._1)

  it should "let a full iterative table count repeats and recover during its delayed error pulse" in {
    test(new BoundedSparseSymbolHistogramIterative(
      symbolBits = 8,
      maxFrameSymbols = 8,
      maxEntries = 3
    )) { dut =>
      dut.clock.setTimeout(2000)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      def configure(frameId: Int, count: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.symbolCount.poke(count.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def send(values: Seq[Int]): Unit = {
        values.zipWithIndex.foreach { case (value, index) =>
          dut.io.in.bits.symbol.poke(value.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
      }

      val values = Seq(9, 1, 5, 1, 9, 5, 1, 9)
      configure(frameId = 41, count = values.size)
      send(values)
      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      val oracle = expected(values)
      dut.io.out.bits.frameId.expect(41.U)
      dut.io.out.bits.symbolCount.expect(values.size.U)
      dut.io.out.bits.entryCount.expect(3.U)
      oracle.zipWithIndex.foreach { case ((symbol, frequency), index) =>
        dut.io.out.bits.entries(index).symbol.expect(symbol.U)
        dut.io.out.bits.entries(index).frequency.expect(frequency.U)
      }
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.cfg.ready.expect(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      // A marker failure is reported on the following cycle. The abort has
      // already reopened cfg, so the recovery command is accepted with error.
      configure(frameId = 42, count = 2)
      dut.io.in.bits.symbol.poke(7.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)

      dut.io.cfg.bits.frameId.poke(43.U)
      dut.io.cfg.bits.symbolCount.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)

      send(Seq(255))
      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.bits.frameId.expect(43.U)
      dut.io.out.bits.entryCount.expect(1.U)
      dut.io.out.bits.entries(0).symbol.expect(255.U)
      dut.io.out.bits.entries(0).frequency.expect(1.U)
    }
  }

  it should "make one-hot commit exactly equivalent and keep II two at full capacity" in {
    test(new BoundedSparseSymbolHistogramPipelined(
      symbolBits = 8,
      maxFrameSymbols = 8,
      maxEntries = 3,
      useOneHotMatchCommit = true
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(51.U)
      dut.io.cfg.bits.symbolCount.poke(8.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val values = Seq(9, 1, 5, 1, 9, 5, 1, 9)
      var cycle = 0
      var previousFire = Option.empty[Int]
      values.zipWithIndex.foreach { case (value, index) =>
        dut.io.in.bits.symbol.poke(value.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycle += 1
        }
        previousFire.foreach(last => assert(cycle - last == 2))
        previousFire = Some(cycle)
        dut.clock.step()
        cycle += 1
      }
      dut.io.in.valid.poke(false.B)

      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      val oracle = expected(values)
      dut.io.out.bits.frameId.expect(51.U)
      dut.io.out.bits.entryCount.expect(3.U)
      oracle.zipWithIndex.foreach { case ((symbol, frequency), index) =>
        dut.io.out.bits.entries(index).symbol.expect(symbol.U)
        dut.io.out.bits.entries(index).frequency.expect(frequency.U)
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "give pipelined capacity failure priority over simultaneous marker faults" in {
    test(new BoundedSparseSymbolHistogramPipelined(
      symbolBits = 8,
      maxFrameSymbols = 4,
      maxEntries = 3
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.cfg.bits.frameId.poke(61.U)
      dut.io.cfg.bits.symbolCount.poke(4.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      Seq(1, 2, 3).zipWithIndex.foreach { case (value, index) =>
        dut.io.in.bits.symbol.poke(value.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.in.bits.symbol.poke(4.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)

      // Unsupported zero length is also a same-transfer pulse and leaves idle.
      dut.io.cfg.bits.frameId.poke(62.U)
      dut.io.cfg.bits.symbolCount.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
