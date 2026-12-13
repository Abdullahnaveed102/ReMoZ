/*
 * ReMoZ | szx | SzxMinMaxSubstitutionSpec
 *
 * - Remain byte-identical on the frozen unsigned corner workload.
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{pokeSampleBeat, pokeSzxConfig}
import modularhwcomp.testutil.SzxSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Proves that the isolated P3A architecture emits canonical ZXI1 bytes. */
class SzxMinMaxSubstitutionSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZXI1 P3 min/max treatment"

  it should "remain byte-identical on the frozen unsigned corner workload" in {
    test(new SzxSimpleIntCompressorCombinationalMinMax(
      sampleBits = 16, maxBlockSize = 64, outBytes = 4
    )) { dut =>
      val samples = Seq[BigInt](
        65535, 0, 32768, 9, 9, 9, 40000, 39999, 40001, 1, 2)
      val expected = SzxSimpleIntGolden.compress(
        samples, elementBits = 16, blockSize = 3, quantStep = 1)
      val observed = ArrayBuffer.empty[Int]
      val random = new Random(0x503aL)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeSzxConfig(
        dut.io.cfg.bits,
        frameId = 93,
        sourceItems = samples.size,
        elementBits = 16,
        blockSize = 3,
        quantStep = 1
      )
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
          pokeSampleBeat(
            dut.io.in.bits,
            samples(sendIndex),
            start = sendIndex == 0,
            end = sendIndex == samples.size - 1
          )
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
      dut.io.result.bits.blockCount.expect(4.U)
    }
  }
}
