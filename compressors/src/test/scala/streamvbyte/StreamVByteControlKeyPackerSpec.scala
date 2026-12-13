/*
 * ReMoZ | streamvbyte | StreamVByteControlKeyPackerSpec
 *
 * - Place lane zero in the low key bits and retain its group record.
 * - Emit a zero-padded key for a partial final group.
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies reference key ordering, atomic metadata, canonical padding, and stalls. */
class StreamVByteControlKeyPackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteControlKeyPacker"

  private def drive(
      dut: StreamVByteControlKeyPacker,
      values: Seq[BigInt],
      codes: Seq[Int],
      dataBytes: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.in.bits.nValues.poke(values.size.U)
    dut.io.in.bits.dataBytes.poke(dataBytes.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    for (index <- 0 until 4) {
      dut.io.in.bits.values(index).poke(if (index < values.size) values(index).U else 0.U)
      dut.io.in.bits.codes(index).poke(if (index < codes.size) codes(index).U else 0.U)
    }
    dut.io.in.valid.poke(true.B)
  }

  it should "place lane zero in the low key bits and retain its group record" in {
    test(new StreamVByteControlKeyPacker(valueBits = 32)) { dut =>
      drive(
        dut,
        Seq[BigInt](1, 256, 65536, BigInt("ffffffff", 16)),
        Seq(0, 1, 2, 3),
        dataBytes = 10,
        start = true,
        end = false
      )
      dut.io.out.ready.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.key.expect("he4".U)
      dut.io.out.bits.dataBytes.expect(10.U)
      dut.io.out.bits.values(3).expect(BigInt("ffffffff", 16).U)
      dut.clock.step(3)
      dut.io.out.bits.key.expect("he4".U)

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "emit a zero-padded key for a partial final group" in {
    test(new StreamVByteControlKeyPacker(valueBits = 32)) { dut =>
      dut.io.out.ready.poke(true.B)
      drive(
        dut,
        Seq[BigInt](BigInt("ffffffff", 16), 1, 256),
        Seq(3, 0, 1),
        dataBytes = 7,
        start = true,
        end = true
      )

      dut.io.out.bits.key.expect("h13".U)
      dut.io.out.bits.nValues.expect(3.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
    }
  }
  it should "pack the maximum legal 16-bit control key" in {
    test(new StreamVByteControlKeyPacker(valueBits = 16)) { dut =>
      dut.io.out.ready.poke(true.B)
      drive(
        dut,
        Seq.fill(4)(BigInt(65535)),
        Seq(1, 1, 1, 1),
        dataBytes = 8,
        start = true,
        end = true
      )

      dut.io.out.bits.key.expect("h55".U)
      dut.io.out.bits.dataBytes.expect(8.U)
      dut.clock.step()
    }
  }

}
