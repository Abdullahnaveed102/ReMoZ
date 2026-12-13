/*
 * ReMoZ | coding | BlockOffsetEncoderSpec
 *
 * - Convert a signed block to unsigned offsets and clear padding.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.signedBits
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies exact minimum-relative codes for signed sample bit patterns. */
class BlockOffsetEncoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockOffsetEncoder"

  it should "convert a signed block to unsigned offsets and clear padding" in {
    test(new BlockOffsetEncoder(sampleBits = 16, maxBlockSize = 6)) { dut =>
      val samples = Seq[BigInt](-10, -5, 0, 5)
      val raw = samples.map(signedBits(_, 16))

      dut.io.in.bits.tag.frameId.poke(4.U)
      dut.io.in.bits.tag.blockIndex.poke(3.U)
      dut.io.in.bits.tag.itemCount.poke(samples.size.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (index <- 0 until 6) {
        dut.io.in.bits.samples(index).poke(if (index < raw.size) raw(index).U else "hffff".U)
      }
      dut.io.in.bits.min.poke(signedBits(-10, 16).U)
      dut.io.in.bits.max.poke(signedBits(5, 16).U)
      dut.io.in.bits.range.poke(15.U)
      dut.io.in.bits.bitWidth.poke(4.U)
      dut.io.in.bits.constant.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)

      dut.io.out.bits.base.expect(signedBits(-10, 16).U)
      Seq(0, 5, 10, 15, 0, 0).zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.offsets(index).expect(value.U)
      }
    }
  }
}
