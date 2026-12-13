/*
 * ReMoZ | coding | BlockOffsetDecoderSpec
 *
 * - Reconstruct the original block from minimum-relative offsets.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.signedBits
import org.scalatest.flatspec.AnyFlatSpec

/** Confirms modular base addition reconstructs signed and padding lanes exactly. */
class BlockOffsetDecoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockOffsetDecoder"

  it should "reconstruct the original block from minimum-relative offsets" in {
    test(new BlockOffsetDecoder(sampleBits = 16, maxBlockSize = 6)) { dut =>
      dut.io.in.bits.tag.frameId.poke(4.U)
      dut.io.in.bits.tag.blockIndex.poke(3.U)
      dut.io.in.bits.tag.itemCount.poke(4.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.base.poke(signedBits(-10, 16).U)
      dut.io.in.bits.bitWidth.poke(4.U)
      Seq(0, 5, 10, 15, 99, 99).zipWithIndex.foreach { case (value, index) =>
        dut.io.in.bits.offsets(index).poke(value.U)
      }
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)

      val expected = Seq[BigInt](-10, -5, 0, 5).map(signedBits(_, 16)) ++ Seq(BigInt(0), BigInt(0))
      expected.zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.samples(index).expect(value.U)
      }
    }
  }
}
