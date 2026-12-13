/*
 * ReMoZ | blocking | BlockSchedulerSpec
 *
 * - Divide a ten-sample frame into 4, 4, and 2 sample blocks.
 * - Mark every sample as a block when blockSize is one.
 */

package modularhwcomp.blocking

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.pokeSampleBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies runtime block boundaries, partial final blocks, identity, and stalls. */
class BlockSchedulerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockScheduler"

  it should "divide a ten-sample frame into 4, 4, and 2 sample blocks" in {
    test(new BlockScheduler(sampleBits = 16, maxBlockSize = 8)) { dut =>
      val samples = (0 until 10).map(BigInt(_))
      val observed = ArrayBuffer.empty[(BigInt, Int, Boolean, Boolean, Boolean, Boolean)]
      val random = new Random(0xb10c)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(9.U)
      dut.io.cfg.bits.blockSize.poke(4.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < samples.size && cycles < 1000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
            start = sendIndex == 0, end = sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          dut.io.out.bits.frameId.expect(9.U)
          observed += ((
            dut.io.out.bits.sample.peek().litValue,
            dut.io.out.bits.blockIndex.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean,
            dut.io.out.bits.blockStart.peek().litToBoolean,
            dut.io.out.bits.blockEnd.peek().litToBoolean
          ))
        }

        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      val expected = samples.indices.map { index =>
        (
          samples(index), index / 4, index == 0, index == samples.size - 1,
          index % 4 == 0, index % 4 == 3 || index == samples.size - 1
        )
      }
      assert(observed.toSeq == expected)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "mark every sample as a block when blockSize is one" in {
    test(new BlockScheduler(sampleBits = 8, maxBlockSize = 4)) { dut =>
      dut.io.cfg.bits.frameId.poke(3.U)
      dut.io.cfg.bits.blockSize.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      for (index <- 0 until 3) {
        pokeSampleBeat(dut.io.in.bits, index, start = index == 0, end = index == 2)
        dut.io.in.valid.poke(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.blockIndex.expect(index.U)
        dut.io.out.bits.blockStart.expect(true.B)
        dut.io.out.bits.blockEnd.expect(true.B)
        dut.clock.step()
      }
    }
  }
}
