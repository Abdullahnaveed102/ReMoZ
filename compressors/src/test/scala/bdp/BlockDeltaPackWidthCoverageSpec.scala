/*
 * ReMoZ | bdp | BlockDeltaPackWidthCoverageSpec
 *
 * Check block delta packing across integer widths.
 * - Encode and reconstruct signed and unsigned sample blocks.
 */

package modularhwcomp.pipelines.blockdeltapack

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Proves that the parameterized complete recipe also covers 8- and 32-bit data. */
class BlockDeltaPackWidthCoverageSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockDeltaPack width coverage"

  Seq(
    (8, false, Seq[BigInt](0, 1, 255, 2, 3, 3, 200)),
    (8, true, Seq[BigInt](-128, -127, -1, 0, 1, 126, 127, -64, -64)),
    (32, false, Seq[BigInt](0, 4294967295L, 2147483648L, 2147483647L, 1, 17, 17)),
    (32, true, Seq[BigInt](-2147483648L, -1, 0, 2147483647L, -9, -9, 17))
  ).foreach { case (bits, signed, hostValues) =>
    it should s"round-trip $bits-bit ${if (signed) "signed" else "unsigned"} blocks" in {
      test(new BlockDeltaPackRoundTripHarness(
        sampleBits = bits, maxBlockSize = 8, busBytes = 4, signedData = signed)) { dut =>
        val values = if (signed) hostValues.map(signedBits(_, bits)) else hostValues
        val observed = ArrayBuffer.empty[BigInt]

        dut.io.compressorCfg.valid.poke(false.B)
        dut.io.decompressorCfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.io.compressorResult.ready.poke(false.B)
        dut.io.decompressorResult.ready.poke(false.B)

        pokeCommand(dut.io.compressorCfg.bits.frame, 51, values.size, values.size,
          elementBits = bits, signed = signed)
        dut.io.compressorCfg.bits.blockSize.poke(4.U)
        pokeCommand(dut.io.decompressorCfg.bits, 51, 0, values.size,
          elementBits = bits, signed = signed)
        dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
        dut.io.compressorCfg.valid.poke(true.B)
        dut.io.decompressorCfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.compressorCfg.valid.poke(false.B)
        dut.io.decompressorCfg.valid.poke(false.B)

        var inputIndex = 0
        var cycles = 0
        while (observed.size < values.size && cycles < 50000) {
          if (inputIndex < values.size) {
            pokeSampleBeat(dut.io.in.bits, values(inputIndex),
              start = inputIndex == 0, end = inputIndex == values.size - 1)
            dut.io.in.valid.poke(true.B)
          } else dut.io.in.valid.poke(false.B)
          val inputFire = dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
          if (dut.io.out.valid.peek().litToBoolean) {
            observed += dut.io.out.bits.samples(0).peek().litValue
          }
          dut.clock.step()
          if (inputFire) inputIndex += 1
          cycles += 1
        }
        assert(cycles < 50000 && observed.toSeq == values)

        dut.io.in.valid.poke(false.B)
        while (!dut.io.compressorResult.valid.peek().litToBoolean ||
               !dut.io.decompressorResult.valid.peek().litToBoolean) dut.clock.step()
        dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
        dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
      }
    }
  }
}
