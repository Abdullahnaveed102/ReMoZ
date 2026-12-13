/*
 * ReMoZ | qsm | QuantizedSparseMapSimpleIntCompressorSpec
 *
 * - Emit the exact three-mode oracle stream under arbitrary stalls.
 */

package modularhwcomp.pipelines.quantizedsparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Byte-exact full-pipeline comparison with the independent QSM1 oracle. */
class QuantizedSparseMapSimpleIntCompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "QuantizedSparseMapSimpleIntCompressor"

  private val samples = (0 until 16).map(_ % 10) ++
    Seq.tabulate(16)(index => if (index == 11) 255 else 0) ++ Seq(254)
  private val expected = Seq(
    'Q', 'S', 'M', '1', 8, 16, 0, 0,
    1, 0, 0, 0, 33, 0, 0, 0, 0, 0, 0, 0,
    1, 16, 2, 0x50, 0xa9, 0x0f, 0x95,
    2, 16, 7, 0x00, 0x08, 0x55,
    0, 1, 0xfe
  )

  it should "emit the exact three-mode oracle stream under arbitrary stalls" in {
    test(new QuantizedSparseMapSimpleIntCompressor(
      sampleBits = 8,
      maxBlockSize = 16,
      outBytes = 4,
      parallelLanes = 4
    )) { dut =>
      val observed = ArrayBuffer.empty[Int]
      val random = new Random(0x51534d31)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits.frame, 86, samples.size, samples.size,
        elementBits = 8, signed = false)
      dut.io.cfg.bits.blockSize.poke(16.U)
      dut.io.cfg.bits.errorBound.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 30000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) {
          holding = true
        }
        if (holding) {
          pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
            start = sendIndex == 0, end = sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count) {
            observed += ((data >> (8 * lane)) & 0xff).toInt
          }
        }
        dut.clock.step()
        if (inputFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 30000)
      assert(sendIndex == samples.size)
      assert(observed.toSeq == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(samples.size.U)
      dut.io.result.bits.outputBytes(0).expect(expected.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }
}
