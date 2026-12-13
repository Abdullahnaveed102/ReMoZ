/*
 * ReMoZ | prediction | DeltaDecoderSpec
 *
 * - Reconstruct extreme signed samples from exact deltas.
 */

package modularhwcomp.prediction

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCodeBeat, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Reconstructs directed extreme samples from independently calculated deltas. */
class DeltaDecoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "DeltaDecoder"

  it should "reconstruct extreme signed samples from exact deltas" in {
    test(new DeltaDecoder(sampleBits = 32)) { dut =>
      val values = Seq[BigInt](
        BigInt(Int.MinValue), BigInt(Int.MaxValue), BigInt(Int.MinValue),
        -1, 0, 1, 1000, 995
      )
      val deltas = values.indices.map { index =>
        if (index == 0) values(index) else values(index) - values(index - 1)
      }
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0xdec0de)
      var sendIndex = 0
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < values.size && cycles < 500) {
        if (sendIndex < deltas.size) {
          pokeCodeBeat(
            dut.io.in.bits,
            signedBits(deltas(sendIndex), 33),
            start = sendIndex == 0,
            end = sendIndex == deltas.size - 1
          )
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) observed += dut.io.out.bits.samples(0).peek().litValue

        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }

      assert(observed.toSeq == values.map(signedBits(_, 32)))
    }
  }
}
