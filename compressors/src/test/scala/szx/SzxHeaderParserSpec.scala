/*
 * ReMoZ | szx | SzxHeaderParserSpec
 *
 * - Recover validated fields from a stalled scalar byte stream.
 * - Report malformed input when the magic is corrupted.
 */

package modularhwcomp.formats.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.pokeByteBeat
import modularhwcomp.testutil.SzxSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies valid header recovery and rejection of corrupted reference headers. */
class SzxHeaderParserSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxHeaderParser"

  it should "recover validated fields from a stalled scalar byte stream" in {
    test(new SzxHeaderParser(sampleBits = 16, maxBlockSize = 256)) { dut =>
      val sourceCount = BigInt("0102030405060708", 16)
      val quantStep = BigInt("80000001", 16)
      val bytes = SzxSimpleIntGolden.header(
        16, blockSize = 130, sourceItems = sourceCount, quantStep = quantStep
      )
      val random = new Random(0xfeed25)
      var index = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (!dut.io.out.valid.peek().litToBoolean && cycles < 1000) {
        if (!holding && index < bytes.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeByteBeat(dut.io.in.bits, bytes(index), 1, start = index == 0, end = false)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)
        val fire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) {
          index += 1
          holding = false
        }
        cycles += 1
      }

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.elementBits.expect(16.U)
      dut.io.out.bits.quantStep.expect(quantStep.U)
      dut.io.out.bits.blockSize.expect(130.U)
      dut.io.out.bits.sourceItemCount.expect(sourceCount.U)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "report malformed input when the magic is corrupted" in {
    test(new SzxHeaderParser(sampleBits = 32, maxBlockSize = 8)) { dut =>
      dut.io.out.ready.poke(true.B)
      pokeByteBeat(dut.io.in.bits, 'B'.toInt, 1, start = true, end = false)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }
  it should "reject a zero quantization step as malformed" in {
    test(new SzxHeaderParser(sampleBits = 16, maxBlockSize = 8)) { dut =>
      val bytes = SzxSimpleIntGolden.header(16, blockSize = 4, sourceItems = 1).updated(5, 0)
        .updated(6, 0).updated(7, 0).updated(8, 0)

      dut.io.out.ready.poke(true.B)
      bytes.take(9).zipWithIndex.foreach { case (byte, index) =>
        pokeByteBeat(dut.io.in.bits, byte, 1, start = index == 0, end = false)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)

      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }

}
