/*
 * ReMoZ | prediction | DeltaEncoderSpec
 *
 * - Encode the full signed-32 delta range under stalls.
 */

package modularhwcomp.prediction

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeSampleBeat, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Covers first-sample coding and the complete signed-32 difference range. */
class DeltaEncoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "DeltaEncoder"

  it should "encode the full signed-32 delta range under stalls" in {
    test(new DeltaEncoder(sampleBits = 32)) { dut =>
      val values = Seq[BigInt](
        BigInt(Int.MinValue), BigInt(Int.MaxValue), BigInt(Int.MinValue),
        -1, 0, 1, 1000, 995
      )
      val deltas = values.indices.map { index =>
        if (index == 0) values(index) else values(index) - values(index - 1)
      }
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0xde17a)
      var sendIndex = 0
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < values.size && cycles < 500) {
        if (sendIndex < values.size) {
          pokeSampleBeat(
            dut.io.in.bits,
            signedBits(values(sendIndex), 32),
            start = sendIndex == 0,
            end = sendIndex == values.size - 1
          )
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) observed += dut.io.out.bits.codes(0).peek().litValue

        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }

      assert(observed.toSeq == deltas.map(signedBits(_, 33)))
    }
  }
}
