/*
 * ReMoZ | spm | SparseMapFusedCollectorSplitterSpec
 *
 * - Match the independent canonical stream through stalls.
 */

package modularhwcomp.pipelines.sparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat}
import modularhwcomp.testutil.SparseMapGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Proves that the P3C fused treatment retains canonical SPM1 bytes. */
class SparseMapFusedCollectorSplitterSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SPM1 P3 fused collector/splitter treatment"

  it should "match the independent canonical stream through stalls" in {
    test(new SparseMapSimpleIntCompressorFusedCollectorSplitter(
      sampleBits = 16, maxBlockSize = 64, outBytes = 4)) { dut =>
      val samples = Seq[BigInt](
        0, 7, 0, 8, 0, 0, 0, 0,
        1, 2, 3, 4, 5, 6, 7, 8,
        0, 0, 65535)
      val blockSize = 8
      val expected = SparseMapGolden.compress(samples, 16, blockSize)
      val observed = ArrayBuffer.empty[Int]
      val random = new Random(0x5a4e3cL)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits.frame, 95, samples.size, samples.size,
        elementBits = 16, signed = false)
      dut.io.cfg.bits.blockSize.poke(blockSize.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 10000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean())
          holding = true
        if (holding) {
          pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
            start = sendIndex == 0, end = sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else dut.io.in.valid.poke(false.B)

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count)
            observed += ((data >> (8 * lane)) & 0xff).toInt
        }
        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 10000)
      assert(sendIndex == samples.size)
      assert(observed.toSeq == expected)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(samples.size.U)
      dut.io.result.bits.outputBytes(0).expect(expected.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }
}
