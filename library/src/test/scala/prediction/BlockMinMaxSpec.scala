/*
 * ReMoZ | prediction | BlockMinMaxSpec
 *
 * - Ignore padding lanes while comparing signed samples.
 * - Use unsigned ordering when selected at elaboration.
 */

package modularhwcomp.statistics

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.signedBits
import org.scalatest.flatspec.AnyFlatSpec

/** Covers signed/unsigned ordering, partial blocks, and stalled-output stability. */
class BlockMinMaxSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockMinMax"

  private def pokeTag(dut: BlockMinMax, count: Int): Unit = {
    dut.io.in.bits.tag.frameId.poke(1.U)
    dut.io.in.bits.tag.blockIndex.poke(2.U)
    dut.io.in.bits.tag.itemCount.poke(count.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
  }

  it should "ignore padding lanes while comparing signed samples" in {
    test(new BlockMinMax(sampleBits = 16, maxBlockSize = 6, signedData = true)) { dut =>
      val valid = Seq[BigInt](-10, 5, -3, 100)
      val lanes = valid.map(signedBits(_, 16)) ++ Seq(signedBits(-32768, 16), signedBits(32767, 16))

      pokeTag(dut, valid.size)
      lanes.indices.foreach(index => dut.io.in.bits.samples(index).poke(lanes(index).U))
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.min.expect(signedBits(-10, 16).U)
      dut.io.out.bits.max.expect(signedBits(100, 16).U)
      dut.clock.step(3)
      dut.io.out.bits.min.expect(signedBits(-10, 16).U)
      dut.io.out.bits.max.expect(signedBits(100, 16).U)

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "use unsigned ordering when selected at elaboration" in {
    test(new BlockMinMax(sampleBits = 8, maxBlockSize = 4, signedData = false)) { dut =>
      val lanes = Seq(250, 3, 128, 0)
      pokeTag(dut, count = 3)
      lanes.indices.foreach(index => dut.io.in.bits.samples(index).poke(lanes(index).U))
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)

      dut.io.out.bits.min.expect(3.U)
      dut.io.out.bits.max.expect(250.U)
    }
  }
}
