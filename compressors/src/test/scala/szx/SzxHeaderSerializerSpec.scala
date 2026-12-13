/*
 * ReMoZ | szx | SzxHeaderSerializerSpec
 *
 * - Emit the exact reference header through randomized backpressure.
 * - End an empty stream on the final header byte.
 */

package modularhwcomp.formats.szx

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.pokeSzxConfig
import modularhwcomp.testutil.SzxSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks all fixed header fields, byte order, framing, and output stability. */
class SzxHeaderSerializerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxHeaderSerializer"

  it should "emit the exact reference header through randomized backpressure" in {
    test(new SzxHeaderSerializer(maxBlockSize = 256)) { dut =>
      val sourceCount = BigInt("0102030405060708", 16)
      val expected = SzxSimpleIntGolden.header(16, blockSize = 130, sourceItems = sourceCount)
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val random = new Random(0x5a1)

      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      pokeSzxConfig(dut.io.cfg.bits, 7, sourceCount, 16, 130)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var cycles = 0
      while (observed.size < expected.size && cycles < 1000) {
        dut.io.out.ready.poke(random.nextBoolean().B)
        if (dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        cycles += 1
      }

      assert(observed.map(_._1).toSeq == expected)
      assert(observed.head._2)
      assert(observed.tail.forall(!_._2))
      assert(observed.forall(!_._3))
    }
  }

  it should "end an empty stream on the final header byte" in {
    test(new SzxHeaderSerializer(maxBlockSize = 8)) { dut =>
      dut.io.out.ready.poke(true.B)
      pokeSzxConfig(dut.io.cfg.bits, 8, 0, 8, 4)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var bytes = 0
      while (bytes < 25) {
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.frameEnd.expect((bytes == 24).B)
          bytes += 1
        }
        dut.clock.step()
      }
    }
  }
}
