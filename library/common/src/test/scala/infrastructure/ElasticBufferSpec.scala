/*
 * ReMoZ | infrastructure | ElasticBufferSpec
 *
 * - Retain ordering and framing through independent stalls.
 * - Isolate a full producer from same-cycle consumer ready.
 */

package modularhwcomp.infrastructure

import chisel3._
import chiseltest._
import modularhwcomp.protocol.ByteBeat
import modularhwcomp.testutil.ProtocolTestUtils.pokeByteBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exercises ordering and framing through independently randomized queue stalls. */
class ElasticBufferSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ElasticBuffer"

  it should "retain ordering and framing through independent stalls" in {
    test(new ElasticBuffer(new ByteBeat(2), entries = 2)) { dut =>
      val inputs = Seq(
        (BigInt("0201", 16), 2, true, false),
        (BigInt("0403", 16), 2, false, false),
        (BigInt("0005", 16), 1, false, true)
      )
      val outputs = ArrayBuffer.empty[(BigInt, Int, Boolean, Boolean)]
      val random = new Random(0xe1a5)
      var send = 0
      var held: Option[(BigInt, Int, Boolean, Boolean)] = None

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      for (_ <- 0 until 100 if outputs.size < inputs.size) {
        if (held.isEmpty && send < inputs.size && random.nextBoolean()) {
          held = Some(inputs(send))
        }

        held match {
          case Some((data, count, start, end)) =>
            pokeByteBeat(dut.io.in.bits, data, count, start, end)
            dut.io.in.valid.poke(true.B)
          case None => dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean

        if (outFire) {
          outputs += ((
            dut.io.out.bits.data.peek().litValue,
            dut.io.out.bits.nBytes.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }

        dut.clock.step()
        if (inFire) {
          send += 1
          held = None
        }
      }

      assert(outputs.toSeq == inputs)
    }
  }

  it should "isolate a full producer from same-cycle consumer ready" in {
    test(new ElasticBuffer(
      new ByteBeat(2), entries = 2, isolateReady = true)) { dut =>
      dut.io.in.valid.poke(true.B)
      pokeByteBeat(dut.io.in.bits, BigInt("0201", 16), 2, true, false)
      dut.io.out.ready.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()

      pokeByteBeat(dut.io.in.bits, BigInt("0403", 16), 2, false, true)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      // With both slots occupied, consumer ready cannot open a combinational
      // producer-ready path. Space becomes visible only after the clock edge.
      dut.io.in.ready.expect(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(BigInt("0201", 16).U)
      dut.clock.step()

      dut.io.in.ready.expect(true.B)
      dut.io.out.bits.data.expect(BigInt("0403", 16).U)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  for ((depth, isolated) <- Seq((1, false), (2, true), (3, false), (5, true))) {
    it should s"preserve complete beats across stalls, reset and reuse at depth $depth (isolated=$isolated)" in {
      test(new ElasticBuffer(new ByteBeat(2), entries = depth, isolateReady = isolated)) { dut =>
        type Beat = (BigInt, Int, Boolean, Boolean)
        var fifo = Vector.empty[Beat]
        val rng = new Random(0xb05aL + depth)
        val sizes = scala.collection.mutable.Set.empty[Int]
        var next = 0
        var held: Option[Beat] = None
        var resetsWithData = 0
        var simultaneous = 0
        var stallCycles = 0

        def step(valid: Boolean, ready: Boolean, reset: Boolean = false): Unit = {
          if (valid && held.isEmpty) {
            next += 1
            // The two metadata bits deliberately vary independently of the payload.
            held = Some((BigInt((next * 40507) & 0xffff), 1 + (next & 1),
              (next & 2) != 0, (next & 4) != 0))
          }
          val b = held.getOrElse((BigInt(0xdead), 0, false, false))
          pokeByteBeat(dut.io.in.bits, b._1, b._2, b._3, b._4)
          dut.io.in.valid.poke(held.nonEmpty.B)
          dut.io.out.ready.poke(ready.B)
          dut.reset.poke(reset.B)
          if (reset) {
            if (fifo.nonEmpty) resetsWithData += 1
            dut.clock.step()
            fifo = Vector.empty
            held = None
          } else {
            sizes += fifo.size
            val accept = fifo.size < depth || (!isolated && ready)
            dut.io.in.ready.expect(accept.B)
            dut.io.out.valid.expect(fifo.nonEmpty.B)
            fifo.headOption.foreach { case (data, n, first, last) =>
              dut.io.out.bits.data.expect(data.U)
              dut.io.out.bits.nBytes.expect(n.U)
              dut.io.out.bits.frameStart.expect(first.B)
              dut.io.out.bits.frameEnd.expect(last.B)
            }
            val push = held.nonEmpty && accept
            val pop = fifo.nonEmpty && ready
            if (push && pop) simultaneous += 1
            if (fifo.nonEmpty && !ready) stallCycles += 1
            if (pop) fifo = fifo.tail
            if (push) { fifo = fifo :+ b; held = None }
            dut.clock.step()
          }
        }
        step(false, false, reset = true)
        for (_ <- 0 until depth + 2) step(true, false)
        step(true, false, reset = true) // discard a full queue and an unaccepted beat
        for (_ <- 0 until 3 * depth + 2) step(true, true)
        for (i <- 0 until 256) step(rng.nextBoolean(), rng.nextBoolean(), reset = i % 47 == 46)
        for (_ <- 0 until depth + 2) step(false, true)
        assert(fifo.isEmpty && held.isEmpty)
        assert(sizes == (0 to depth).toSet && resetsWithData > 0 && simultaneous > 0 && stallCycles > 0)
      }
    }
  }

}
