/*
 * ReMoZ | zfp | ZfpPrecisionMetadataStripperSpec
 *
 * - Pass coefficients and tags unchanged through randomized stalls.
 */

package modularhwcomp.families.zfp

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Checks metadata removal without changing coefficients or block identity. */
class ZfpPrecisionMetadataStripperSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpPrecisionMetadataStripper"

  it should "pass coefficients and tags unchanged through randomized stalls" in {
    test(new ZfpPrecisionMetadataStripper) { dut =>
      val random = new Random(0x2f057a)
      var sent = 0
      var observed = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed < 128 && cycles < 5000) {
        if (!holding && sent < 128 && random.nextBoolean()) holding = true
        if (holding) {
          dut.io.in.bits.tag.frameId.poke(78.U)
          dut.io.in.bits.tag.blockIndex.poke(sent.U)
          dut.io.in.bits.tag.itemCount.poke((sent % 4 + 1).U)
          dut.io.in.bits.tag.lastBlock.poke((sent == 127).B)
          for (lane <- 0 until 4) {
            dut.io.in.bits.coefficients(lane).poke((sent * 4 + lane).U)
          }
          dut.io.in.bits.precision.poke((sent % 32 + 1).U)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean

        if (outFire) {
          dut.io.out.bits.tag.blockIndex.expect(observed.U)
          for (lane <- 0 until 4) {
            dut.io.out.bits.coefficients(lane).expect((observed * 4 + lane).U)
          }
        }

        dut.clock.step()
        if (inFire) {
          sent += 1
          holding = false
        }
        if (outFire) observed += 1
        cycles += 1
      }

      assert(cycles < 5000)
      assert(sent == 128 && observed == 128)
    }
  }
}
