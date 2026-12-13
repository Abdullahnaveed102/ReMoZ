/*
 * ReMoZ | szp | SzpFp32HeaderSpec
 *
 * - Emit the exact upstream one-thread prefix under stalls.
 * - Recover a signed q0 and exact bound from upstream bytes.
 */

package modularhwcomp.formats.szp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Exact selected-upstream SZp FP32 header and malformed-stream tests. */
class SzpFp32HeaderSpec extends AnyFlatSpec with ChiselScalatestTester {
  private val Bound001 = BigInt("3a83126f", 16)
  private val SignedQ0 = BigInt("fffffb1f", 16)
  private val Expected = Vector(
    0x3a, 0x83, 0x12, 0x6f,
    0, 0, 0, 0, 0, 0, 0, 0,
    0x1f, 0xfb, 0xff, 0xff)

  behavior of "SzpFp32HeaderSerializer"

  it should "emit the exact upstream one-thread prefix under stalls" in {
    test(new SzpFp32HeaderSerializer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.first.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frame.contractVersion.poke(1.U)
      dut.io.cfg.bits.frame.frameId.poke(9.U)
      dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
      dut.io.cfg.bits.frame.inputItemCount.poke(2.U)
      dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
      dut.io.cfg.bits.frame.sourceItemCount.poke(2.U)
      dut.io.cfg.bits.frame.elementBits.poke(32.U)
      dut.io.cfg.bits.frame.signedData.poke(false.B)
      dut.io.cfg.bits.frame.flags.poke(0.U)
      dut.io.cfg.bits.errorBoundBits.poke(Bound001.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.first.bits.codes(0).poke(SignedQ0.U)
      dut.io.first.bits.nCodes.poke(1.U)
      dut.io.first.bits.frameStart.poke(true.B)
      dut.io.first.bits.frameEnd.poke(false.B)
      dut.io.first.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.first.valid.poke(false.B)

      val bytes = ArrayBuffer.empty[Int]
      var cycles = 0
      while (bytes.length < Expected.length && cycles < 100) {
        val ready = cycles % 4 != 1
        dut.io.out.ready.poke(ready.B)
        if (ready && dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect(bytes.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(false.B)
          bytes += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(bytes.toVector == Expected)
    }
  }

  behavior of "SzpFp32HeaderParser"

  it should "recover a signed q0 and exact bound from upstream bytes" in {
    test(new SzpFp32HeaderParser) { dut =>
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.frameId.poke(9.U)
      dut.io.cfg.bits.sourceItemCount.poke(2.U)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      Expected.indices.foreach { index =>
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.data.poke(Expected(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.errorBoundBits.expect(Bound001.U)
      dut.io.out.bits.firstQuantBits.expect(SignedQ0.U)
      dut.clock.step(2)
      dut.io.out.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject a dirty thread offset before publishing a header" in {
    test(new SzpFp32HeaderParser) { dut =>
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.frameId.poke(4.U)
      dut.io.cfg.bits.sourceItemCount.poke(2.U)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      Expected.take(5).zipWithIndex.foreach { case (original, index) =>
        dut.io.in.bits.data.poke((if (index == 4) 1 else original).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(false.B)
    }
  }
}
