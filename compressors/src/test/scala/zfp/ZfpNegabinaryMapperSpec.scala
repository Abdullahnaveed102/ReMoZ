/*
 * ReMoZ | zfp | ZfpNegabinaryMapperSpec
 *
 * - Match the local C mapper at signed and mask boundaries.
 * - Match an independent modulo-2^32 model for random lanes.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ZfpCoefficientGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Locks the identity-order 0xaaaaaaaa mapping against C-derived vectors. */
class ZfpNegabinaryMapperSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpNegabinaryMapper"

  private def hex(value: String): BigInt = BigInt(value, 16)

  it should "match the local C mapper at signed and mask boundaries" in {
    test(new ZfpNegabinaryMapper) { dut =>
      val cases = Seq(
        hex("00000000") -> hex("00000000"),
        hex("00000001") -> hex("00000001"),
        hex("ffffffff") -> hex("00000003"),
        hex("00000002") -> hex("00000006"),
        hex("fffffffe") -> hex("00000002"),
        hex("7fffffff") -> hex("80000003"),
        hex("80000000") -> hex("80000000"),
        hex("aaaaaaaa") -> hex("fffffffe"),
        hex("55555555") -> hex("55555555")
      )

      dut.io.out.ready.poke(true.B)
      cases.grouped(4).zipWithIndex.foreach { case (group, blockIndex) =>
        val source = group.map(_._1) ++ Seq.fill(4 - group.size)(BigInt(0))
        val expected = group.map(_._2) ++ Seq.fill(4 - group.size)(BigInt(0))

        dut.io.in.bits.tag.frameId.poke(71.U)
        dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
        dut.io.in.bits.tag.itemCount.poke(group.size.U)
        dut.io.in.bits.tag.lastBlock.poke((blockIndex == 2).B)
        for (lane <- 0 until 4) dut.io.in.bits.coefficients(lane).poke(source(lane).U)
        dut.io.in.valid.poke(true.B)

        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.tag.itemCount.expect(group.size.U)
        for (lane <- 0 until 4) {
          dut.io.out.bits.coefficients(lane).expect(expected(lane).U)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }

  it should "match an independent modulo-2^32 model for random lanes" in {
    test(new ZfpNegabinaryMapper) { dut =>
      val random = new Random(0x2f0a0a)
      dut.io.out.ready.poke(true.B)

      for (index <- 0 until 256) {
        val source = Seq.fill(4)(
          BigInt(random.nextInt()) & ZfpCoefficientGolden.Mask32
        )
        val expected = source.map(ZfpCoefficientGolden.map)

        dut.io.in.bits.tag.frameId.poke(72.U)
        dut.io.in.bits.tag.blockIndex.poke(index.U)
        dut.io.in.bits.tag.itemCount.poke(((index % 4) + 1).U)
        dut.io.in.bits.tag.lastBlock.poke((index == 255).B)
        for (lane <- 0 until 4) dut.io.in.bits.coefficients(lane).poke(source(lane).U)
        dut.io.in.valid.poke(true.B)

        for (lane <- 0 until 4) {
          dut.io.out.bits.coefficients(lane).expect(expected(lane).U)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
    }
  }
}
