/*
 * ReMoZ | spm | SparseMapWidthCoverageSpec
 *
 * - Round-trip full-range 8-bit values.
 * - Round-trip SInt8 two's-complement values and preserve signed metadata.
 */

package modularhwcomp.pipelines.sparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Confirms that the parameterized complete pair preserves narrow and wide data. */
class SparseMapWidthCoverageSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SparseMap width parameterization"

  private def runWidth(
      bits: Int,
      signed: Boolean,
      samples: Seq[BigInt]
  ): Unit = {
    test(new SparseMapRoundTripHarness(
      sampleBits = bits, maxBlockSize = 8, busBytes = 4)) { dut =>
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)

      pokeCommand(dut.io.compressorCfg.bits.frame, 70 + bits,
        samples.size, samples.size, elementBits = bits, signed = signed)
      dut.io.compressorCfg.bits.blockSize.poke(5.U)
      pokeCommand(dut.io.decompressorCfg.bits, 70 + bits,
        0, samples.size, elementBits = bits, signed = signed)
      dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
      dut.io.compressorCfg.valid.poke(true.B)
      dut.io.decompressorCfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)

      val observed = ArrayBuffer.empty[BigInt]
      var sendIndex = 0
      var cycles = 0
      while (observed.size < samples.size && cycles < 20000) {
        if (sendIndex < samples.size) {
          pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
            start = sendIndex == 0, end = sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.samples(0).peek().litValue
        }
        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }
      assert(cycles < 20000)
      assert(observed.toSeq == samples)
      while (!dut.io.compressorResult.valid.peek().litToBoolean ||
             !dut.io.decompressorResult.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
    }
  }

  it should "round-trip full-range 8-bit values" in {
    runWidth(8, signed = false,
      Seq[BigInt](0, 255, 0, 1, 2, 3, 0, 254, 0, 0, 9))
  }

  it should "round-trip SInt8 two's-complement values and preserve signed metadata" in {
    runWidth(8, signed = true,
      Seq[BigInt](0, 127, 128, 255, 0, 1, 254, 0, 129, 0, 42))
  }

  it should "round-trip full-range 32-bit values" in {
    runWidth(32, signed = false, Seq[BigInt](
      0, BigInt("ffffffff", 16), 0, BigInt("80000000", 16),
      1, 2, 3, 0, BigInt("7fffffff", 16), 0, 42
    ))
  }
}
