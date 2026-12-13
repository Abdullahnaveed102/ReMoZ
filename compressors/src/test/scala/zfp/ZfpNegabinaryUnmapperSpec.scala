/*
 * ReMoZ | zfp | ZfpNegabinaryUnmapperSpec
 *
 * - Invert C-derived boundaries and random mapped coefficients.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ZfpCoefficientGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies every mapped word returns to its original 32-bit coefficient pattern. */
class ZfpNegabinaryUnmapperSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpNegabinaryUnmapper"

  it should "invert C-derived boundaries and random mapped coefficients" in {
    test(new ZfpNegabinaryUnmapper) { dut =>
      val random = new Random(0x2f0d0e)
      val boundaries = Seq[BigInt](
        0, 1, BigInt("ffffffff", 16), 2, BigInt("fffffffe", 16),
        BigInt("7fffffff", 16), BigInt("80000000", 16),
        BigInt("aaaaaaaa", 16), BigInt("55555555", 16)
      )
      val sources = boundaries.grouped(4).map(
        group => group ++ Seq.fill(4 - group.size)(BigInt(0))
      ).toSeq ++ Seq.fill(256)(
        Seq.fill(4)(BigInt(random.nextInt()) & ZfpCoefficientGolden.Mask32)
      )

      dut.io.out.ready.poke(true.B)
      sources.zipWithIndex.foreach { case (source, index) =>
        val mapped = source.map(ZfpCoefficientGolden.map)

        dut.io.in.bits.tag.frameId.poke(73.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(((index % 4) + 1).U)
        dut.io.in.bits.tag.lastBlock.poke((index == sources.size - 1).B)
        for (lane <- 0 until 4) dut.io.in.bits.coefficients(lane).poke(mapped(lane).U)
        dut.io.in.valid.poke(true.B)

        dut.io.out.valid.expect(true.B)
        for (lane <- 0 until 4) {
          dut.io.out.bits.coefficients(lane).expect(source(lane).U)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
