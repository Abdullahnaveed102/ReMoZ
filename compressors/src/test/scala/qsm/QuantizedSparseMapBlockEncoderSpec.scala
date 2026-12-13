/*
 * ReMoZ | qsm | QuantizedSparseMapBlockEncoderSpec
 *
 * - Select exact raw, dense, and sparse records with canonical ties.
 * - Prefer raw over an equal-size zero-width dense candidate.
 */

package modularhwcomp.families.quantizedsparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol.QuantizedSparseMapMode
import org.scalatest.flatspec.AnyFlatSpec

/** Cross-checks all three candidate modes against the independent QSM1 oracle. */
class QuantizedSparseMapBlockEncoderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "QuantizedSparseMapBlockEncoder"

  it should "select exact raw, dense, and sparse records with canonical ties" in {
    test(new QuantizedSparseMapBlockEncoder(
      sampleBits = 8, maxBlockSize = 16, parallelLanes = 4
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.bits.frameId.poke(83.U)
      dut.io.cfg.bits.errorBound.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      def send(index: Int, samples: Seq[Int], last: Boolean): Unit = {
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.tag.frameId.poke(83.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(samples.size.U)
        dut.io.in.bits.tag.lastBlock.poke(last.B)
        for (lane <- 0 until 16) {
          dut.io.in.bits.samples(lane).poke(
            (if (lane < samples.size) samples(lane) else 0).U
          )
        }
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      def waitOutput(): Unit = {
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 1000) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 1000)
      }

      send(0, (0 until 16).map(_ % 10), last = false)
      waitOutput()
      dut.io.out.bits.mode.expect(QuantizedSparseMapMode.DenseQuantized.U)
      dut.io.out.bits.bitWidth.expect(2.U)
      dut.io.out.bits.valueCount.expect(16.U)
      dut.io.out.bits.bitmap.expect(0.U)
      dut.io.out.bits.payload.expect(BigInt("950fa950", 16).U)
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      send(1, Seq.tabulate(16)(index => if (index == 11) 255 else 0),
        last = false)
      waitOutput()
      dut.io.out.bits.mode.expect(QuantizedSparseMapMode.SparseQuantized.U)
      dut.io.out.bits.bitWidth.expect(7.U)
      dut.io.out.bits.bitmap.expect(0x0800.U)
      dut.io.out.bits.valueCount.expect(1.U)
      dut.io.out.bits.payload.expect(0x55.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      send(2, Seq(254), last = true)
      waitOutput()
      dut.io.out.bits.tag.lastBlock.expect(true.B)
      dut.io.out.bits.mode.expect(QuantizedSparseMapMode.Raw.U)
      dut.io.out.bits.bitWidth.expect(0.U)
      dut.io.out.bits.valueCount.expect(1.U)
      dut.io.out.bits.rawValues(0).expect(254.U)
      dut.io.out.bits.payload.expect(0.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "prefer raw over an equal-size zero-width dense candidate" in {
    test(new QuantizedSparseMapBlockEncoder(
      sampleBits = 8, maxBlockSize = 4, parallelLanes = 2
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(84.U)
      dut.io.cfg.bits.errorBound.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.bits.tag.frameId.poke(84.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(1.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.samples(0).poke(0.U)
      for (lane <- 1 until 4) dut.io.in.bits.samples(lane).poke(0.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 500) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 500)
      dut.io.out.bits.mode.expect(QuantizedSparseMapMode.Raw.U)
      dut.io.out.bits.rawValues(0).expect(0.U)
    }
  }
}
