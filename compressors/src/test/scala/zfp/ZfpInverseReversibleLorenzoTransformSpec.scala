/*
 * ReMoZ | zfp | ZfpInverseReversibleLorenzoTransformSpec
 *
 * - Invert known forward coefficients and arbitrary 32-bit blocks.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ZfpGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies the exact inverse order independently of the connected round trip. */
class ZfpInverseReversibleLorenzoTransformSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpInverseReversibleLorenzoTransform"

  it should "invert known forward coefficients and arbitrary 32-bit blocks" in {
    test(new ZfpInverseReversibleLorenzoTransform) { dut =>
      val random = new Random(0x2f01a5)
      val knownSources = Seq(
        Seq[BigInt](0, 0, 0, 0),
        Seq[BigInt](1, 2, 3, 4),
        Seq[BigInt](7, 7, 7, 7),
        Seq[BigInt](10, 20, 20, 10),
        Seq[BigInt](BigInt("ffffffff", 16), 0, 1, BigInt("ffffffff", 16)),
        Seq[BigInt](BigInt("80000000", 16), BigInt("7fffffff", 16), 0,
          BigInt("ffffffff", 16))
      )
      val randomSources = Seq.fill(256)(
        Seq.fill(4)(BigInt(random.nextInt()) & ZfpGolden.Mask32)
      )
      val sources = knownSources ++ randomSources

      dut.io.out.ready.poke(true.B)
      sources.zipWithIndex.foreach { case (source, index) =>
        val coefficients = ZfpGolden.forward(source)

        dut.io.in.bits.tag.frameId.poke(51.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(((index % 4) + 1).U)
        dut.io.in.bits.tag.lastBlock.poke((index == sources.size - 1).B)
        for (lane <- 0 until 4) {
          dut.io.in.bits.coefficients(lane).poke(coefficients(lane).U)
        }
        dut.io.in.valid.poke(true.B)

        dut.io.out.valid.expect(true.B)
        for (lane <- 0 until 4) {
          dut.io.out.bits.values(lane).expect(ZfpGolden.u32(source(lane)).U)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
