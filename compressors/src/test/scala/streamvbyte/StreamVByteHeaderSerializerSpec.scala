/*
 * ReMoZ | streamvbyte | StreamVByteHeaderSerializerSpec
 *
 * - Emit an exact nonempty 32-bit header under stalls.
 * - Terminate an empty frame on the last header byte.
 */

package modularhwcomp.formats.streamvbyte

import chisel3._
import chiseltest._
import modularhwcomp.protocol.ProtocolVersion
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Compares exact reference header bytes through randomized backpressure. */
class StreamVByteHeaderSerializerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteHeaderSerializer"

  private def configure(dut: StreamVByteHeaderSerializer, bits: Int, count: BigInt): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(7.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(count.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(count.U)
    dut.io.cfg.bits.elementBits.poke(bits.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def golden(bits: Int, count: BigInt): Seq[Int] = {
    Seq('S', 'V', 'B', 'I').map(_.toInt) ++ Seq(1, bits, 0, 0) ++
      (0 until 8).map(index => ((count >> (8 * index)) & 0xff).toInt)
  }

  it should "emit an exact nonempty 32-bit header under stalls" in {
    test(new StreamVByteHeaderSerializer) { dut =>
      configure(dut, bits = 32, count = BigInt("102030405", 16))
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val random = new Random(0x53564249L)
      var cycles = 0
      while (observed.size < 16 && cycles < 1000) {
        dut.io.out.ready.poke(random.nextBoolean().B)
        if (dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean) {
          observed += ((dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean))
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.map(_._1) == golden(32, BigInt("102030405", 16)))
      assert(observed.head._2 && observed.tail.forall(!_._2))
      assert(observed.forall(!_._3))
    }
  }

  it should "terminate an empty frame on the last header byte" in {
    test(new StreamVByteHeaderSerializer) { dut =>
      configure(dut, bits = 16, count = 0)
      dut.io.out.ready.poke(true.B)
      val observed = ArrayBuffer.empty[(Int, Boolean)]
      while (observed.size < 16) {
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += ((dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameEnd.peek().litToBoolean))
        }
        dut.clock.step()
      }
      assert(observed.map(_._1) == golden(16, 0))
      assert(observed.dropRight(1).forall(!_._2) && observed.last._2)
    }
  }
}
