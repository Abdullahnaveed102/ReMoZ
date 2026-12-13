/*
 * ReMoZ | coding | HuffmanMsbByteDecoderSpec
 *
 * - Decode through the configured final byte under stalls.
 * - Reject nonzero final padding without emitting the last symbol.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Validates byte-count termination, zero padding, stalls, and frame reuse. */
class HuffmanMsbByteDecoderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HuffmanMsbByteDecoder"

  private val MaxFrame = 16
  private val MaxEntries = 4
  private val MaxCodeBits = 8
  private val MaxBytes = 16

  private case class Entry(symbol: Int, code: Int, length: Int)

  private val entries = Seq(
    Entry(3, 0x0, 1),
    Entry(5, 0x2, 2),
    Entry(9, 0x6, 3),
    Entry(12, 0x7, 3)
  )

  private def configure(
      dut: HuffmanMsbByteDecoder,
      frameId: Int,
      symbolCount: Int,
      byteCount: Int,
      activeEntries: Seq[Entry]
  ): Unit = {
    dut.io.codebook.bits.frameId.poke(frameId.U)
    dut.io.codebook.bits.symbolCount.poke(symbolCount.U)
    dut.io.codebook.bits.entryCount.poke(activeEntries.size.U)
    for (index <- 0 until MaxEntries) {
      val entry =
        activeEntries.lift(index).getOrElse(Entry(0, 0, 0))
      dut.io.codebook.bits.entries(index).symbol.poke(entry.symbol.U)
      dut.io.codebook.bits.entries(index).code.poke(entry.code.U)
      dut.io.codebook.bits.entries(index).bitLength.poke(entry.length.U)
    }
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.byteCount.poke(byteCount.U)
    dut.io.codebook.valid.poke(true.B)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.codebook.ready.peek().litToBoolean ||
        !dut.io.cfg.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.codebook.valid.poke(false.B)
    dut.io.cfg.valid.poke(false.B)
  }

  private def driveByte(
      bits: ByteBeat,
      bytes: Seq[Int],
      index: Int
  ): Unit = {
    bits.data.poke(bytes.lift(index).getOrElse(0).U)
    bits.nBytes.poke(1.U)
    bits.frameStart.poke((index == 0).B)
    bits.frameEnd.poke((index == bytes.size - 1).B)
  }

  it should "decode through the configured final byte under stalls" in {
    test(new HuffmanMsbByteDecoder(
      8,
      MaxFrame,
      MaxEntries,
      MaxCodeBits,
      MaxBytes
    )) { dut =>
      val random = new Random(0x484244)
      dut.io.codebook.valid.poke(false.B)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      configure(dut, 5, 4, 2, entries)
      val bytes = Seq(0x5b, 0x80) // 0 | 10 | 110 | 111, then zero pad.
      val expected = Seq(3, 5, 9, 12)
      val observed = ArrayBuffer.empty[Int]
      var send = 0
      var cycles = 0
      while (observed.size < expected.size && cycles < 1000) {
        val outReady = random.nextBoolean()
        dut.io.out.ready.poke(outReady.B)
        dut.io.in.valid.poke((send < bytes.size).B)
        driveByte(dut.io.in.bits, bytes, send)
        dut.io.error.valid.expect(false.B)
        val inFire =
          send < bytes.size && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && outReady) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == expected.size - 1).B
          )
          observed += dut.io.out.bits.symbol.peek().litValue.toInt
        }
        dut.clock.step()
        if (inFire) send += 1
        cycles += 1
      }
      assert(cycles < 1000)
      assert(send == bytes.size)
      assert(observed.toSeq == expected)
    }
  }

  it should "reject nonzero final padding without emitting the last symbol" in {
    test(new HuffmanMsbByteDecoder(
      8,
      MaxFrame,
      MaxEntries,
      MaxCodeBits,
      MaxBytes
    )) { dut =>
      dut.io.codebook.valid.poke(false.B)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      configure(dut, 6, 4, 2, entries)
      val malformed = Seq(0x5b, 0x81)
      val observed = ArrayBuffer.empty[Int]
      var send = 0
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 200) {
        dut.io.in.valid.poke((send < malformed.size).B)
        driveByte(dut.io.in.bits, malformed, send)
        val inFire =
          send < malformed.size &&
            dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.symbol.peek().litValue.toInt
        }
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          sawError = true
        }
        dut.clock.step()
        if (inFire) send += 1
        cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      assert(sawError)
      assert(observed.toSeq == Seq(3, 5, 9))
      dut.clock.step()

      configure(dut, 7, 3, 1, Seq(Entry(7, 0, 1)))
      dut.io.in.valid.poke(true.B)
      driveByte(dut.io.in.bits, Seq(0), 0)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val recovered = ArrayBuffer.empty[Int]
      cycles = 0
      while (recovered.size < 3 && cycles < 100) {
        assert(
          !dut.io.error.valid.peek().litToBoolean,
          s"unexpected recovery error at cycle $cycles: " +
            dut.io.error.bits.peek().litValue
        )
        if (dut.io.out.valid.peek().litToBoolean) {
          recovered += dut.io.out.bits.symbol.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(recovered.toSeq == Seq(7, 7, 7))
    }
  }
}
