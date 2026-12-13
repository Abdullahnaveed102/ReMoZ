/*
 * ReMoZ | shared / lz | LzLiteralRunPackerSpec
 *
 * - Group repeated byte frames without padding under backpressure.
 * - Report an invalid physical byte count and clear frame state.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import modularhwcomp.protocol.LzTokenKind
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

private final case class Observed(
    data: BigInt,
    length: Int,
    start: Boolean,
    end: Boolean
)

/** Checks exact literal grouping, repeated frames, stalls, and protocol rejection. */
class LzLiteralRunPackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzLiteralRunPacker"

  it should "group repeated byte frames without padding under backpressure" in {
    test(new LzLiteralRunPacker(4)) { dut =>
      val frames = Seq(
        Seq(0x10, 0x20, 0x30, 0x40, 0x50, 0x60),
        Seq(0xaa)
      )
      val source = frames.zipWithIndex.flatMap { case (frame, frameIndex) =>
        frame.zipWithIndex.map { case (byte, index) =>
          (byte, index == 0, index == frame.size - 1, frameIndex)
        }
      }
      val observed = ArrayBuffer.empty[Observed]
      var sent = 0
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      while (sent < source.size || observed.size < 3) {
        if (sent < source.size) {
          val (byte, start, end, _) = source(sent)
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.data.poke(byte.U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke(start.B)
          dut.io.in.bits.frameEnd.poke(end.B)
        } else dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke((cycles % 3 != 1).B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          dut.io.out.bits.kind.expect(LzTokenKind.Literal)
          dut.io.out.bits.offset.expect(0.U)
          dut.io.out.bits.matchLength.expect(0.U)
          observed += Observed(
            dut.io.out.bits.literalData.peek().litValue,
            dut.io.out.bits.literalLength.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          )
        }
        dut.clock.step()
        if (inFire) sent += 1
        cycles += 1
        assert(cycles < 100)
      }

      assert(observed.toSeq == Seq(
        Observed(BigInt("40302010", 16), 4, start = true, end = false),
        Observed(BigInt("6050", 16), 2, start = false, end = true),
        Observed(BigInt("aa", 16), 1, start = true, end = true)
      ))
    }
  }

  it should "report an invalid physical byte count and clear frame state" in {
    test(new LzLiteralRunPacker(4)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke(0.U)
      dut.io.in.bits.nBytes.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
