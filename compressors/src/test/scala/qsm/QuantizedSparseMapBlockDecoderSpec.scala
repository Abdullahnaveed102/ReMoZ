/*
 * ReMoZ | qsm | QuantizedSparseMapBlockDecoderSpec
 *
 * - Decode a dense-sparse-raw oracle sequence and release on raw end.
 */

package modularhwcomp.families.quantizedsparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{QuantizedSparseMapBlock, QuantizedSparseMapMode}
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies exact raw bypass and bounded dense/sparse inverse reconstruction. */
class QuantizedSparseMapBlockDecoderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "QuantizedSparseMapBlockDecoder"

  private def clear(block: QuantizedSparseMapBlock): Unit = {
    block.tag.frameId.poke(85.U)
    block.tag.blockIndex.poke(0.U)
    block.tag.itemCount.poke(1.U)
    block.tag.lastBlock.poke(false.B)
    block.mode.poke(QuantizedSparseMapMode.Raw.U)
    block.bitWidth.poke(0.U)
    block.bitmap.poke(0.U)
    block.valueCount.poke(1.U)
    block.rawValues.foreach(_.poke(0.U))
    block.payload.poke(0.U)
  }

  it should "decode a dense-sparse-raw oracle sequence and release on raw end" in {
    test(new QuantizedSparseMapBlockDecoder(
      sampleBits = 8, maxBlockSize = 16, parallelLanes = 4
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.bits.frameId.poke(85.U)
      dut.io.cfg.bits.errorBound.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      def send(index: Int)(pokeBody: => Unit): Unit = {
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        clear(dut.io.in.bits)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        pokeBody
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

      send(0) {
        dut.io.in.bits.tag.itemCount.poke(16.U)
        dut.io.in.bits.mode.poke(QuantizedSparseMapMode.DenseQuantized.U)
        dut.io.in.bits.bitWidth.poke(2.U)
        dut.io.in.bits.valueCount.poke(16.U)
        dut.io.in.bits.payload.poke(BigInt("950fa950", 16).U)
      }
      waitOutput()
      val originalDense = (0 until 16).map(_ % 10)
      val recoveredDense = originalDense.map(value => ((value + 1) / 3) * 3)
      recoveredDense.zipWithIndex.foreach { case (value, lane) =>
        dut.io.out.bits.samples(lane).expect(value.U)
        assert(math.abs(originalDense(lane) - value) <= 1)
      }
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      send(1) {
        dut.io.in.bits.tag.itemCount.poke(16.U)
        dut.io.in.bits.mode.poke(QuantizedSparseMapMode.SparseQuantized.U)
        dut.io.in.bits.bitWidth.poke(7.U)
        dut.io.in.bits.bitmap.poke(0x0800.U)
        dut.io.in.bits.valueCount.poke(1.U)
        dut.io.in.bits.payload.poke(0x55.U)
      }
      waitOutput()
      for (lane <- 0 until 16) {
        dut.io.out.bits.samples(lane).expect((if (lane == 11) 255 else 0).U)
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      send(2) {
        dut.io.in.bits.tag.lastBlock.poke(true.B)
        dut.io.in.bits.rawValues(0).poke(254.U)
      }
      waitOutput()
      dut.io.out.bits.tag.lastBlock.expect(true.B)
      dut.io.out.bits.samples(0).expect(254.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
