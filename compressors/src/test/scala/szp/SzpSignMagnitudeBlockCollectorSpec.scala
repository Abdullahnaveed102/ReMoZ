/*
 * ReMoZ | szp | SzpSignMagnitudeBlockCollectorSpec
 *
 * - Collect full and short final blocks without padding.
 */

package modularhwcomp.families.szp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Verifies runtime-sized and short-final SZp delta blocks. */
class SzpSignMagnitudeBlockCollectorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpSignMagnitudeBlockCollector"

  it should "collect full and short final blocks without padding" in {
    test(new SzpSignMagnitudeBlockCollector(4)) { dut =>
      dut.io.cfg.bits.frameId.poke(12.U)
      dut.io.cfg.bits.blockSize.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val values = Seq((false, 1), (true, 2), (false, 0), (true, 7), (false, 9))
      val observed = ArrayBuffer.empty[(Int, Seq[(Boolean, BigInt)], Boolean)]
      var sent = 0
      var cycles = 0
      while (observed.size < 2 && cycles < 100) {
        if (sent < values.size) {
          dut.io.in.bits.sign.poke(values(sent)._1.B)
          dut.io.in.bits.magnitude.poke(values(sent)._2.U)
          dut.io.in.bits.frameStart.poke(false.B)
          dut.io.in.bits.frameEnd.poke((sent == values.size - 1).B)
          dut.io.in.valid.poke(true.B)
        } else dut.io.in.valid.poke(false.B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          val count = dut.io.out.bits.tag.itemCount.peek().litValue.toInt
          val lanes = (0 until count).map(i =>
            dut.io.out.bits.signs(i).peek().litToBoolean ->
              dut.io.out.bits.magnitudes(i).peek().litValue)
          observed += ((count, lanes, dut.io.out.bits.tag.lastBlock.peek().litToBoolean))
        }
        dut.clock.step()
        if (inFire) sent += 1
        cycles += 1
      }
      assert(observed.map(_._1) == Seq(3, 2))
      assert(observed.flatMap(_._2) == values.map { case (s, m) => s -> BigInt(m) })
      assert(observed.map(_._3) == Seq(false, true))
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
