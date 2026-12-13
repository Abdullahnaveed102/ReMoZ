/*
 * ReMoZ | coding | RiceFixedRemainderCodecSpec
 *
 * - Emit each fixed field MSB first and reserve metadata.
 * - Round-trip every canonical UInt8 remainder for k zero through five.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Exact fixed-field ordering, zero-width, inverse, and recovery tests. */
class RiceFixedRemainderCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "RiceFixedRemainderEncoder"

  private def configure(
      dut: RiceFixedRemainderEncoder,
      count: Int,
      k: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(19.U)
    dut.io.cfg.bits.codeCount.poke(count.U)
    dut.io.cfg.bits.k.poke(k.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def encode(
      dut: RiceFixedRemainderEncoder,
      values: Seq[Int],
      k: Int
  ): Vector[(Boolean, Boolean, Boolean)] = {
    configure(dut, values.size, k)
    val bits = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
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
        val held = (
          dut.io.out.bits.bit.peek().litToBoolean,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean)
        dut.io.out.ready.poke(false.B)
        dut.clock.step()
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.bit.expect(held._1.B)
        dut.io.out.ready.poke(true.B)
        bits += held
        dut.clock.step()
      }
    }
    dut.io.out.ready.poke(false.B)
    bits.toVector
  }

  it should "emit each fixed field MSB first and reserve metadata" in {
    test(new RiceFixedRemainderEncoder(8, 8, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.info.ready.poke(false.B)
      dut.clock.step()

      val bits = encode(dut, Vector(1, 2, 7), k = 3)
      assert(bits.map(_._1) == Vector(
        false, false, true, false, true, false, true, true, true))
      assert(bits.zipWithIndex.forall { case ((_, start, end), index) =>
        start == (index == 0) && end == (index == bits.size - 1)
      })
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.frameId.expect(19.U)
      dut.io.info.bits.codeCount.expect(3.U)
      dut.io.info.bits.k.expect(3.U)
      dut.io.info.bits.bitCount.expect(9.U)
      dut.clock.step(2)
      dut.io.info.valid.expect(true.B)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "round-trip every canonical UInt8 remainder for k zero through five" in {
    for (k <- 0 to 5) {
      val values = (0 until (1 << k)).toVector
      var encoded = Vector.empty[(Boolean, Boolean, Boolean)]
      test(new RiceFixedRemainderEncoder(8, 32, 5)) { dut =>
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.info.ready.poke(true.B)
        dut.clock.step()
        encoded = encode(dut, values, k)
        assert(encoded.size == values.size * k)
      }

      test(new RiceFixedRemainderDecoder(8, 32, 5)) { dut =>
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.cfg.bits.frameId.poke(19.U)
        dut.io.cfg.bits.codeCount.poke(values.size.U)
        dut.io.cfg.bits.k.poke(k.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val decoded = ArrayBuffer.empty[(Int, Boolean, Boolean)]
        if (k > 0) {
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
        } else {
          while (decoded.size < values.size) {
            if (dut.io.out.valid.peek().litToBoolean) {
              decoded += ((
                dut.io.out.bits.codes(0).peek().litValue.toInt,
                dut.io.out.bits.frameStart.peek().litToBoolean,
                dut.io.out.bits.frameEnd.peek().litToBoolean))
            }
            dut.clock.step()
          }
        }
        assert(decoded.map(_._1).toVector == values)
        assert(decoded.zipWithIndex.forall { case ((_, start, end), index) =>
          start == (index == 0) && end == (index == values.size - 1)
        })
      }
    }
  }

  it should "report zero bits for k zero and reject noncanonical values" in {
    test(new RiceFixedRemainderEncoder(8, 4, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(false.B)
      dut.clock.step()

      val noBits = encode(dut, Vector(0, 0, 0), k = 0)
      assert(noBits.isEmpty)
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.codeCount.expect(3.U)
      dut.io.info.bits.k.expect(0.U)
      dut.io.info.bits.bitCount.expect(0.U)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
      dut.io.info.ready.poke(false.B)

      configure(dut, 1, k = 3)
      dut.io.in.bits.codes(0).poke(8.U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
    }
  }

  it should "reject an early physical frame end before publishing a code" in {
    test(new RiceFixedRemainderDecoder(8, 4, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.bits.frameId.poke(0.U)
      dut.io.cfg.bits.codeCount.poke(1.U)
      dut.io.cfg.bits.k.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.bit.poke(true.B)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
    }
  }
}
