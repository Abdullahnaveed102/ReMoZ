/*
 * ReMoZ | zfp | ZfpHeaderSpec
 *
 * - Emit the exact C header for one, seven, and maximum counts.
 * - Reject counts outside the 48-bit metadata range and recover.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{StreamStatus, ZfpInt32FileFormat}
import org.scalatest.flatspec.AnyFlatSpec

/** Exact header bytes, full count range, validation, and recovery. */
class ZfpHeaderSerializerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpHeaderSerializer"

  it should "emit the exact C header for one, seven, and maximum counts" in {
    test(new ZfpHeaderSerializer) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      val cases = Seq(
        BigInt(1) -> BigInt("88000000000000000570667a", 16),
        BigInt(7) -> BigInt("88000000000000600570667a", 16),
        ZfpInt32FileFormat.MaxHeaderItems ->
          BigInt("880ffffffffffff00570667a", 16)
      )
      cases.zipWithIndex.foreach { case ((count, expected), index) =>
        dut.io.in.bits.frameId.poke((10 + index).U)
        dut.io.in.bits.sourceItemCount.poke(count.U)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.data.expect(expected.U)
        dut.io.out.bits.bitCount.expect(96.U)
        dut.io.out.bits.frameStart.expect(true.B)
        dut.io.out.bits.frameEnd.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "reject counts outside the 48-bit metadata range and recover" in {
    test(new ZfpHeaderSerializer) { dut =>
      dut.io.out.ready.poke(true.B)

      Seq(BigInt(0), ZfpInt32FileFormat.MaxHeaderItems + 1).foreach { count =>
        dut.io.in.bits.frameId.poke(20.U)
        dut.io.in.bits.sourceItemCount.poke(count.U)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.in.bits.sourceItemCount.poke(7.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
    }
  }
}

class ZfpHeaderParserSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpHeaderParser"

  private val Header7 = BigInt("88000000000000600570667a", 16)

  it should "recover the count from the exact C header under a stall" in {
    test(new ZfpHeaderParser) { dut =>
      dut.io.in.bits.data.poke(Header7.U)
      dut.io.in.bits.bitCount.poke(96.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.sourceItemCount.expect(7.U)
      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.sourceItemCount.expect(7.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject corrupt identity, metadata, mode, and markers then recover" in {
    test(new ZfpHeaderParser) { dut =>
      dut.io.out.ready.poke(true.B)

      val corrupt = Seq(
        Header7 ^ 1,                         // magic
        Header7 ^ (BigInt(1) << 32),        // type
        Header7 ^ (BigInt(1) << 84),        // mode
        Header7
      )
      corrupt.zipWithIndex.foreach { case (data, index) =>
        dut.io.in.bits.data.poke(data.U)
        dut.io.in.bits.bitCount.poke((if (index == 3) 95 else 96).U)
        dut.io.in.bits.frameStart.poke(true.B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.in.bits.data.poke(Header7.U)
      dut.io.in.bits.bitCount.poke(96.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.sourceItemCount.expect(7.U)
    }
  }
}
