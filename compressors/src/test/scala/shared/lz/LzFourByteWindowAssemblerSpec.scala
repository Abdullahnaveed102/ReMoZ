/*
 * ReMoZ | shared / lz | LzFourByteWindowAssemblerSpec
 *
 * - Emit exact Snappy-style rolling windows under randomized stalls.
 * - Stop LZ4-style searching before consuming the reserved tail.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

private final case class ObservedWindow(
    word: BigInt,
    position: Int,
    start: Boolean,
    end: Boolean
)

/** Verifies rolling byte order, search boundaries, short frames, and recovery. */
class LzFourByteWindowAssemblerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzFourByteWindowAssembler"

  private def configure(
      dut: LzFourByteWindowAssembler,
      frameId: Int,
      sourceBytes: Int,
      searchLookahead: Int,
      reservedTail: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sourceBytes.poke(sourceBytes.U)
    dut.io.cfg.bits.maxOffset.poke(64.U)
    dut.io.cfg.bits.searchLookaheadBytes.poke(searchLookahead.U)
    dut.io.cfg.bits.reservedTailBytes.poke(reservedTail.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def runFrame(
      dut: LzFourByteWindowAssembler,
      frameId: Int,
      bytes: Seq[Int],
      searchLookahead: Int,
      reservedTail: Int
  ): (Seq[ObservedWindow], Int) = {
    configure(dut, frameId, bytes.size, searchLookahead, reservedTail)
    val random = new Random(0x4c5a1000L + frameId)
    val observed = ArrayBuffer.empty[ObservedWindow]
    var sent = 0
    var done = false
    var windowCount = -1
    var cycles = 0
    dut.io.done.ready.poke(true.B)

    while (!done && cycles < 500) {
      if (sent < bytes.size) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(bytes(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == bytes.size - 1).B)
      } else {
        dut.io.in.valid.poke(false.B)
      }
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inputFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        observed += ObservedWindow(
          dut.io.out.bits.word.peek().litValue,
          dut.io.out.bits.position.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )
      }
      if (dut.io.done.valid.peek().litToBoolean) {
        dut.io.done.bits.frameId.expect(frameId.U)
        dut.io.done.bits.sourceBytes.expect(bytes.size.U)
        windowCount = dut.io.done.bits.windowCount.peek().litValue.toInt
        done = true
      }
      dut.clock.step()
      if (inputFire) sent += 1
      cycles += 1
    }

    assert(done && sent == bytes.size && cycles < 500)
    (observed.toSeq, windowCount)
  }

  private def word(bytes: Seq[Int], position: Int): BigInt =
    (0 until 4).foldLeft(BigInt(0)) { (value, lane) =>
      value | (BigInt(bytes(position + lane)) << (8 * lane))
    }

  it should "emit exact Snappy-style rolling windows under randomized stalls" in {
    test(new LzFourByteWindowAssembler(maxFrameBytes = 32)) { dut =>
      val bytes = (0 until 8).map(index => 0x20 + index)
      val (windows, count) = runFrame(
        dut, frameId = 1, bytes = bytes, searchLookahead = 4, reservedTail = 0)
      val expected = (0 to 4).map { position =>
        ObservedWindow(
          word(bytes, position),
          position,
          start = position == 0,
          end = position == 4
        )
      }
      assert(windows == expected)
      assert(count == expected.size)
    }
  }

  it should "stop LZ4-style searching before consuming the reserved tail" in {
    test(new LzFourByteWindowAssembler(maxFrameBytes = 32)) { dut =>
      val bytes = (0 until 16).map(index => (index * 13 + 7) & 0xff)
      val (windows, count) = runFrame(
        dut, frameId = 2, bytes = bytes, searchLookahead = 12, reservedTail = 5)
      assert(windows.map(_.position) == (0 to 4))
      assert(windows.last.end)
      assert(count == 5)

      val short = runFrame(
        dut, frameId = 3, bytes = Seq(1, 2, 3), searchLookahead = 4, reservedTail = 0)
      assert(short._1.isEmpty)
      assert(short._2 == 0)

      val empty = runFrame(
        dut, frameId = 4, bytes = Seq.empty, searchLookahead = 4, reservedTail = 0)
      assert(empty._1.isEmpty)
      assert(empty._2 == 0)
    }
  }

  it should "reject an invalid physical byte count and become configurable again" in {
    test(new LzFourByteWindowAssembler(maxFrameBytes = 32)) { dut =>
      configure(dut, frameId = 5, sourceBytes = 1,
        searchLookahead = 4, reservedTail = 0)
      dut.io.out.ready.poke(true.B)
      dut.io.done.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke(0.U)
      dut.io.in.bits.nBytes.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
