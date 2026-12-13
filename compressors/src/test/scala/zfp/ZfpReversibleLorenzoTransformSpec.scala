/*
 * ReMoZ | zfp | ZfpReversibleLorenzoTransformSpec
 *
 * - Match the reference uint32 arithmetic at signed overflow boundaries.
 * - Match an independent modulo-2^32 model for random blocks.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ZfpGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Compares forward lifting against C-derived edge vectors and an independent model. */
class ZfpReversibleLorenzoTransformSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpReversibleLorenzoTransform"

  private def hex(value: String): BigInt = BigInt(value, 16)

  it should "match the reference uint32 arithmetic at signed overflow boundaries" in {
    test(new ZfpReversibleLorenzoTransform) { dut =>
      val cases: Seq[(Seq[BigInt], Seq[BigInt])] = Seq(
        Seq(0, 0, 0, 0).map(BigInt(_)) ->
          Seq(0, 0, 0, 0).map(BigInt(_)),
        Seq(1, 2, 3, 4).map(BigInt(_)) ->
          Seq(1, 1, 0, 0).map(BigInt(_)),
        Seq(7, 7, 7, 7).map(BigInt(_)) ->
          Seq(7, 0, 0, 0).map(BigInt(_)),
        Seq[BigInt](10, 20, 20, 10) ->
          Seq[BigInt](10, 10, hex("fffffff6"), 0),
        Seq[BigInt](hex("ffffffff"), 0, 1, hex("ffffffff")) ->
          Seq[BigInt](hex("ffffffff"), 1, 0, hex("fffffffd")),
        Seq[BigInt](hex("80000000"), hex("7fffffff"), 0, hex("ffffffff")) ->
          Seq[BigInt](hex("80000000"), hex("ffffffff"), hex("80000002"), hex("fffffffc"))
      )

      dut.io.out.ready.poke(true.B)
      cases.zipWithIndex.foreach { case ((source, expected), index) =>
        dut.io.in.bits.tag.frameId.poke(41.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(4.U)
        dut.io.in.bits.tag.lastBlock.poke((index == cases.size - 1).B)
        for (lane <- 0 until 4) dut.io.in.bits.values(lane).poke(source(lane).U)
        dut.io.in.valid.poke(true.B)

        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.tag.blockIndex.expect(index.U)
        for (lane <- 0 until 4) {
          dut.io.out.bits.coefficients(lane).expect(expected(lane).U)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }

  it should "match an independent modulo-2^32 model for random blocks" in {
    test(new ZfpReversibleLorenzoTransform) { dut =>
      val random = new Random(0x2f0f0d)
      dut.io.out.ready.poke(true.B)

      for (index <- 0 until 256) {
        val source = Seq.fill(4)(BigInt(random.nextInt()) & ZfpGolden.Mask32)
        val expected = ZfpGolden.forward(source)

        dut.io.in.bits.tag.frameId.poke(42.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(((index % 4) + 1).U)
        dut.io.in.bits.tag.lastBlock.poke((index == 255).B)
        for (lane <- 0 until 4) dut.io.in.bits.values(lane).poke(source(lane).U)
        dut.io.in.valid.poke(true.B)

        dut.io.out.valid.expect(true.B)
        for (lane <- 0 until 4) {
          dut.io.out.bits.coefficients(lane).expect(expected(lane).U)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
