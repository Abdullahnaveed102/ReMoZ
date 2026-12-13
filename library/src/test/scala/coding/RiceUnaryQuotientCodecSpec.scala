/*
 * ReMoZ | coding | RiceUnaryQuotientCodecSpec
 *
 * - Emit exact fields and reserve stable size metadata.
 * - Exhaust UInt8 quotients and decode the exact framed values.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Bit-exact reciprocal, stall, domain, framing, and recovery tests. */
class RiceUnaryQuotientCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "RiceUnaryQuotientEncoder"

  private def configure(
      dut: RiceUnaryQuotientEncoder,
      count: Int,
      k: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(7.U)
    dut.io.cfg.bits.codeCount.poke(count.U)
    dut.io.cfg.bits.k.poke(k.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def encode(
      dut: RiceUnaryQuotientEncoder,
      values: Seq[Int],
      k: Int,
      random: Option[Random] = None
  ): Vector[(Boolean, Boolean, Boolean)] = {
    configure(dut, values.size, k)
    val result = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
    values.zipWithIndex.foreach { case (value, index) =>
      dut.io.in.bits.codes(0).poke(value.U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      while (dut.io.out.valid.peek().litToBoolean) {
        val ready = random.forall(_.nextInt(4) != 0)
        val held = (
          dut.io.out.bits.bit.peek().litToBoolean,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean)
        dut.io.out.ready.poke(ready.B)
        dut.clock.step()
        if (ready) result += held
        else {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.bit.expect(held._1.B)
          dut.io.out.bits.frameStart.expect(held._2.B)
          dut.io.out.bits.frameEnd.expect(held._3.B)
        }
      }
    }
    dut.io.out.ready.poke(false.B)
    result.toVector
  }

  it should "emit exact fields and reserve stable size metadata" in {
    test(new RiceUnaryQuotientEncoder(8, 8, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.info.ready.poke(false.B)
      dut.clock.step()

      val bits = encode(
        dut, Vector(0, 1, 3), k = 2, Some(new Random(0x121L)))
      assert(bits.map(_._1) ==
        Vector(true, false, true, false, false, false, true))
      assert(bits.zipWithIndex.forall { case ((_, start, end), index) =>
        start == (index == 0) && end == (index == bits.size - 1)
      })
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.frameId.expect(7.U)
      dut.io.info.bits.codeCount.expect(3.U)
      dut.io.info.bits.k.expect(2.U)
      dut.io.info.bits.bitCount.expect(7.U)
      dut.clock.step(3)
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.bitCount.expect(7.U)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "exhaust UInt8 quotients and decode the exact framed values" in {
    val values = (0 until 256).toVector
    var encoded = Vector.empty[(Boolean, Boolean, Boolean)]
    test(new RiceUnaryQuotientEncoder(8, 256, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
      encoded = encode(dut, values, k = 0)
      assert(encoded.size == values.map(_ + 1).sum)
    }

    test(new RiceUnaryQuotientDecoder(8, 256, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.bits.frameId.poke(7.U)
      dut.io.cfg.bits.codeCount.poke(values.size.U)
      dut.io.cfg.bits.k.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val decoded = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      encoded.foreach { case (bit, start, end) =>
        dut.io.in.bits.bit.poke(bit.B)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          decoded += ((
            dut.io.out.bits.codes(0).peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean))
          dut.clock.step()
        }
      }
      assert(decoded.map(_._1).toVector == values)
      assert(decoded.zipWithIndex.forall { case ((_, start, end), index) =>
        start == (index == 0) && end == (index == values.size - 1)
      })
    }
  }

  it should "reject an impossible quotient and recover on the next frame" in {
    test(new RiceUnaryQuotientEncoder(4, 4, 3)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()

      configure(dut, 1, k = 2)
      dut.io.in.bits.codes(0).poke(4.U) // floor(15 / 4) is three
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
      dut.clock.step()

      val recovered = encode(dut, Vector(3), k = 2)
      assert(recovered.map(_._1) == Vector(false, false, false, true))
    }
  }

  it should "reject an overlong unary run, drain, and decode a clean frame" in {
    test(new RiceUnaryQuotientDecoder(4, 2, 3)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      def decoderConfig(): Unit = {
        dut.io.cfg.bits.frameId.poke(0.U)
        dut.io.cfg.bits.codeCount.poke(1.U)
        dut.io.cfg.bits.k.poke(2.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      decoderConfig()
      for (index <- 0 until 4) {
        dut.io.in.bits.bit.poke(false.B)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
      dut.clock.step()

      dut.io.in.bits.bit.poke(true.B)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      decoderConfig()
      dut.io.in.bits.bit.poke(true.B)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.codes(0).expect(0.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
    }
  }
}
