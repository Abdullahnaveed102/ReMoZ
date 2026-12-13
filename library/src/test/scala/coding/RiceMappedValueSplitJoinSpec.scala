/*
 * ReMoZ | coding | RiceMappedValueSplitJoinSpec
 *
 * - Exhaustively split every UInt8 value for k zero through five.
 * - Drain a malformed mapped frame and accept the next command.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exhaustive reciprocal, independent-stall, framing, and recovery tests. */
class RiceMappedValueSplitJoinSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "RiceMappedValueSplitter"

  private def configureSplitter(
      dut: RiceMappedValueSplitter,
      count: Int,
      k: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(31.U)
    dut.io.cfg.bits.codeCount.poke(count.U)
    dut.io.cfg.bits.k.poke(k.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def configureJoiner(
      dut: RiceMappedValueJoiner,
      count: Int,
      k: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(31.U)
    dut.io.cfg.bits.codeCount.poke(count.U)
    dut.io.cfg.bits.k.poke(k.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  it should "exhaustively split every UInt8 value for k zero through five" in {
    for (k <- 0 to 5) {
      test(new RiceMappedValueSplitter(8, 256, 5)) { dut =>
        val random = new Random(0x12100L + k)
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.quotient.ready.poke(false.B)
        dut.io.remainder.ready.poke(false.B)
        dut.clock.step()
        configureSplitter(dut, 256, k)

        val quotients = ArrayBuffer.empty[(Int, Boolean, Boolean)]
        val remainders = ArrayBuffer.empty[(Int, Boolean, Boolean)]
        for (value <- 0 until 256) {
          dut.io.in.bits.codes(0).poke(value.U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((value == 0).B)
          dut.io.in.bits.frameEnd.poke((value == 255).B)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
          dut.io.in.valid.poke(false.B)

          var quotientDone = false
          var remainderDone = false
          while (!quotientDone || !remainderDone) {
            val quotientReady = random.nextInt(4) != 0
            val remainderReady = random.nextInt(3) != 0
            dut.io.quotient.ready.poke(quotientReady.B)
            dut.io.remainder.ready.poke(remainderReady.B)
            if (!quotientDone &&
                dut.io.quotient.valid.peek().litToBoolean &&
                quotientReady) {
              quotients += ((
                dut.io.quotient.bits.codes(0).peek().litValue.toInt,
                dut.io.quotient.bits.frameStart.peek().litToBoolean,
                dut.io.quotient.bits.frameEnd.peek().litToBoolean))
              quotientDone = true
            }
            if (!remainderDone &&
                dut.io.remainder.valid.peek().litToBoolean &&
                remainderReady) {
              remainders += ((
                dut.io.remainder.bits.codes(0).peek().litValue.toInt,
                dut.io.remainder.bits.frameStart.peek().litToBoolean,
                dut.io.remainder.bits.frameEnd.peek().litToBoolean))
              remainderDone = true
            }
            dut.clock.step()
          }
        }

        val mask = (1 << k) - 1
        assert(quotients.map(_._1).toVector ==
          (0 until 256).map(_ >> k).toVector)
        assert(remainders.map(_._1).toVector ==
          (0 until 256).map(_ & mask).toVector)
        assert(quotients.zipWithIndex.forall {
          case ((_, start, end), index) =>
            start == (index == 0) && end == (index == 255)
        })
        assert(remainders.zipWithIndex.forall {
          case ((_, start, end), index) =>
            start == (index == 0) && end == (index == 255)
        })
      }
    }
  }

  it should "drain a malformed mapped frame and accept the next command" in {
    test(new RiceMappedValueSplitter(8, 4, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.quotient.ready.poke(true.B)
      dut.io.remainder.ready.poke(true.B)
      dut.clock.step()
      configureSplitter(dut, 2, 3)

      dut.io.in.bits.codes(0).poke(9.U)
      dut.io.in.bits.nCodes.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.quotient.valid.expect(false.B)
      dut.io.remainder.valid.expect(false.B)

      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      configureSplitter(dut, 1, 3)

      dut.io.in.bits.codes(0).poke(23.U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.quotient.valid.expect(true.B)
      dut.io.quotient.bits.codes(0).expect(2.U)
      dut.io.remainder.valid.expect(true.B)
      dut.io.remainder.bits.codes(0).expect(7.U)
    }
  }

  behavior of "RiceMappedValueJoiner"

  it should "exhaustively reconstruct every UInt8 value for k zero through five" in {
    for (k <- 0 to 5) {
      test(new RiceMappedValueJoiner(8, 256, 5)) { dut =>
        val random = new Random(0x12180L + k)
        dut.io.cfg.valid.poke(false.B)
        dut.io.quotient.valid.poke(false.B)
        dut.io.remainder.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.clock.step()
        configureJoiner(dut, 256, k)

        val reconstructed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
        val mask = (1 << k) - 1
        for (value <- 0 until 256) {
          dut.io.quotient.bits.codes(0).poke((value >> k).U)
          dut.io.remainder.bits.codes(0).poke((value & mask).U)
          dut.io.quotient.bits.nCodes.poke(1.U)
          dut.io.remainder.bits.nCodes.poke(1.U)
          dut.io.quotient.bits.frameStart.poke((value == 0).B)
          dut.io.remainder.bits.frameStart.poke((value == 0).B)
          dut.io.quotient.bits.frameEnd.poke((value == 255).B)
          dut.io.remainder.bits.frameEnd.poke((value == 255).B)

          // A lone quotient may not be consumed without its paired remainder.
          if (value == 0) {
            dut.io.quotient.valid.poke(true.B)
            dut.io.remainder.valid.poke(false.B)
            dut.io.quotient.ready.expect(false.B)
            dut.clock.step(2)
          }
          dut.io.quotient.valid.poke(true.B)
          dut.io.remainder.valid.poke(true.B)
          while (!dut.io.quotient.ready.peek().litToBoolean ||
              !dut.io.remainder.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
          dut.io.quotient.valid.poke(false.B)
          dut.io.remainder.valid.poke(false.B)

          var accepted = false
          while (!accepted) {
            val ready = random.nextInt(4) != 0
            dut.io.out.ready.poke(ready.B)
            if (dut.io.out.valid.peek().litToBoolean && ready) {
              reconstructed += ((
                dut.io.out.bits.codes(0).peek().litValue.toInt,
                dut.io.out.bits.frameStart.peek().litToBoolean,
                dut.io.out.bits.frameEnd.peek().litToBoolean))
              accepted = true
            }
            dut.clock.step()
          }
        }
        assert(reconstructed.map(_._1).toVector == (0 until 256).toVector)
        assert(reconstructed.zipWithIndex.forall {
          case ((_, start, end), index) =>
            start == (index == 0) && end == (index == 255)
        })
      }
    }
  }

  it should "reject a mismatched pair, drain both branches, and recover" in {
    test(new RiceMappedValueJoiner(8, 4, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.quotient.valid.poke(false.B)
      dut.io.remainder.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      configureJoiner(dut, 2, 2)

      dut.io.quotient.bits.codes(0).poke(1.U)
      dut.io.remainder.bits.codes(0).poke(2.U)
      dut.io.quotient.bits.nCodes.poke(1.U)
      dut.io.remainder.bits.nCodes.poke(1.U)
      dut.io.quotient.bits.frameStart.poke(true.B)
      dut.io.remainder.bits.frameStart.poke(true.B)
      dut.io.quotient.bits.frameEnd.poke(false.B)
      dut.io.remainder.bits.frameEnd.poke(true.B)
      dut.io.quotient.valid.poke(true.B)
      dut.io.remainder.valid.poke(true.B)
      dut.clock.step()
      dut.io.quotient.valid.poke(false.B)
      dut.io.remainder.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)

      dut.io.quotient.bits.frameStart.poke(false.B)
      dut.io.quotient.bits.frameEnd.poke(true.B)
      dut.io.quotient.valid.poke(true.B)
      dut.clock.step()
      dut.io.quotient.valid.poke(false.B)
      configureJoiner(dut, 1, 2)

      dut.io.quotient.bits.codes(0).poke(3.U)
      dut.io.remainder.bits.codes(0).poke(1.U)
      dut.io.quotient.bits.frameStart.poke(true.B)
      dut.io.remainder.bits.frameStart.poke(true.B)
      dut.io.quotient.bits.frameEnd.poke(true.B)
      dut.io.remainder.bits.frameEnd.poke(true.B)
      dut.io.quotient.valid.poke(true.B)
      dut.io.remainder.valid.poke(true.B)
      dut.clock.step()
      dut.io.quotient.valid.poke(false.B)
      dut.io.remainder.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.codes(0).expect(13.U)
    }
  }

  it should "reject noncanonical fields and invalid elaboration parameters" in {
    test(new RiceMappedValueJoiner(4, 2, 3)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.quotient.valid.poke(false.B)
      dut.io.remainder.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      configureJoiner(dut, 1, 2)
      dut.io.quotient.bits.codes(0).poke(4.U)
      dut.io.remainder.bits.codes(0).poke(0.U)
      dut.io.quotient.bits.nCodes.poke(1.U)
      dut.io.remainder.bits.nCodes.poke(1.U)
      dut.io.quotient.bits.frameStart.poke(true.B)
      dut.io.remainder.bits.frameStart.poke(true.B)
      dut.io.quotient.bits.frameEnd.poke(true.B)
      dut.io.remainder.bits.frameEnd.poke(true.B)
      dut.io.quotient.valid.poke(true.B)
      dut.io.remainder.valid.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
      dut.io.out.valid.expect(false.B)
    }

    assertThrows[IllegalArgumentException](
      new RiceMappedValueSplitter(1, 63, 0))
    assertThrows[IllegalArgumentException](
      new RiceMappedValueJoiner(16, 0, 13))
    assertThrows[IllegalArgumentException](
      new RiceMappedValueSplitter(16, 63, 16))
  }
}
